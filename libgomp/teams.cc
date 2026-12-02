/* Copyright (C) 2018-2026 Free Software Foundation, Inc.
   Contributed by Jakub Jelinek <jakub@redhat.com>.

   This file is part of the GNU Offloading and Multi Processing Library
   (libgomp).

   Libgomp is free software; you can redistribute it and/or modify it
   under the terms of the GNU General Public License as published by
   the Free Software Foundation; either version 3, or (at your option)
   any later version.

   Libgomp is distributed in the hope that it will be useful, but WITHOUT ANY
   WARRANTY; without even the implied warranty of MERCHANTABILITY or FITNESS
   FOR A PARTICULAR PURPOSE.  See the GNU General Public License for
   more details.

   Under Section 7 of GPL version 3, you are granted additional
   permissions described in the GCC Runtime Library Exception, version
   3.1, as published by the Free Software Foundation.

   You should have received a copy of the GNU General Public License and
   a copy of the GCC Runtime Library Exception along with this program;
   see the files COPYING3 and COPYING.RUNTIME respectively.  If not, see
   <http://www.gnu.org/licenses/>.  */

/* This file handles the host TEAMS construct.  */

#include "libgomp.h"
#include <limits.h>
#include <stdlib.h>
#include "omp-tools.h"
#include "ompt.h"

#include <stdio.h>

void
GOMP_teams_reg (void (*fn) (void *), void *data, unsigned int num_teams,
		unsigned int thread_limit, unsigned int flags)
{
  struct gomp_thread *thr = gomp_thread ();
  (void) flags;
  unsigned old_thread_limit_var = 0;
  if (thread_limit == 0)
    thread_limit = gomp_teams_thread_limit_var;
  if (thread_limit)
    {
      struct gomp_task_icv *icv = gomp_icv (true);
      old_thread_limit_var = icv->thread_limit_var;
      icv->thread_limit_var
	= thread_limit > INT_MAX ? UINT_MAX : thread_limit;
    }
  if (num_teams == 0)
    num_teams = gomp_nteams_var ? gomp_nteams_var : 3;
  thr->num_teams = num_teams - 1;
#if LIBGOMP_OMPT_SUPPORT
  struct gomp_task *encountering_task;
  /* True if we need to restore the old team parallel data.  */
  bool has_old_team = false;
  ompt_data_t old_parallel_data;
  if (__gomp::ompt::active_p ())
    {
      if (!thr->ts.team)
	{
	  /* Create new team for teams region.  */
	  thr->ts.team = gomp_new_team (1);
	  thr->ts.team->ompt->parallel_data.ptr = NULL;
	}
      else
	{
	  old_parallel_data = thr->ts.team->ompt->parallel_data;
	  thr->ts.team->ompt->parallel_data.ptr = NULL;
	  has_old_team = true;
	}

      __gomp::ompt::task_set_enter_frame_ptr (thr->task);
      __gomp::ompt::emit_parallel_begin ({
	  .encountering_task = thr->task,
	  .requested_parallelism = thr->num_teams + 1,
	  .flags = ompt_parallel_invoker_program | ompt_parallel_league,
	});
    }
  encountering_task = thr->task;
#endif
  for (thr->team_num = 0; thr->team_num < num_teams; thr->team_num++)
    {
#if LIBGOMP_OMPT_SUPPORT
      gomp_task initial_task;
      if (__gomp::ompt::active_p ())
	{
	  gomp_init_task (&initial_task, NULL, &encountering_task->icv);
	  thr->task = &initial_task;
	  __gomp::ompt::emit_implicit_task ({
	      .endpoint = ompt_scope_begin,
	      .actual_parallelism = thr->num_teams + 1,
	      .index = thr->team_num,
	      .flags = ompt_task_initial,
	    });
	}
#endif
    fn (data);
#if LIBGOMP_OMPT_SUPPORT
    if (__gomp::ompt::active_p ())
      {
	__gomp::ompt::emit_implicit_task ({
	    .endpoint = ompt_scope_end,
	    .parallel_data = nullptr,
	    .actual_parallelism = 0,
	    .index = thr->team_num,
	    .flags = ompt_task_initial,
	  });
	gomp_end_task ();
      }
#endif
  }
#if LIBGOMP_OMPT_SUPPORT
  if (__gomp::ompt::active_p ())
    {
      thr->task = encountering_task;
      __gomp::ompt::emit_parallel_end ({
	  .encountering_task = thr->task,
	  .flags = ompt_parallel_invoker_program | ompt_parallel_league,
	});
      __gomp::ompt::task_set_enter_frame_ptr (thr->task, nullptr);
      if (has_old_team) {
	thr->ts.team->ompt->parallel_data = old_parallel_data;
      } else {
	free(thr->ts.team);
	thr->ts.team = NULL;
      }
    }
#endif
  thr->num_teams = 0;
  thr->team_num = 0;
  if (thread_limit)
    {
      struct gomp_task_icv *icv = gomp_icv (true);
      icv->thread_limit_var = old_thread_limit_var;
    }
}

/* For a distribute construct with static schedule, return the team ID and
   number of teams packed into a single complex value. NITER is the total
   number of iterations.  */

_Complex int
GOMP_distribute_static_worksharing (unsigned long long niter)
{
  struct gomp_thread *thr = gomp_thread ();
  unsigned tid = thr->team_num;
  unsigned nteams = thr->num_teams + 1;

  __gomp::ompt::emit_work ({
      .work_type = ompt_work_distribute,
      .endpoint = ompt_scope_beginend,
      .count = niter,
    });
  return nteams + tid * 1I;
}

/* OMPT variant enabled by -fopenmp-ompt.  */

_Complex int
GOMP_distribute_static_worksharing_start (unsigned long long niter)
{
  struct gomp_thread *thr = gomp_thread ();
  unsigned tid = thr->team_num;
  unsigned nteams = thr->num_teams + 1;
  __gomp::ompt::emit_work ({
      .work_type = ompt_work_distribute,
      .endpoint = ompt_scope_begin,
      .count = niter,
    });
  return nteams + tid * 1I;
}

/* Stub for OMPT callback enabled by -fopenmp-ompt=extended. START is the
   starting index of the chunk in the logical iteration space. ITERATIONS is the
   number of iterations in the chunk.  */

void
GOMP_distribute_static_worksharing_dispatch (unsigned long long start,
					     unsigned long long iterations)
{
  if (__gomp::ompt::active_p ())
    {
      ompt_dispatch_chunk_t chunk;
      ompt_data_t instance;
      instance.ptr = &chunk;
      chunk.start = start;
      chunk.iterations = iterations;

      __gomp::ompt::emit_dispatch ({
	  .kind = ompt_dispatch_distribute_chunk,
	  .instance = instance,
	});
    }
}

/* Stub for OMPT callback enabled by -fopenmp-ompt.  */

void
GOMP_distribute_static_worksharing_end (void)
{
  __gomp::ompt::emit_work ({
      .work_type = ompt_work_distribute,
      .endpoint = ompt_scope_end,
      .count = 0,
    });
}

int
omp_get_num_teams (void)
{
  struct gomp_thread *thr = gomp_thread ();
  return thr->num_teams + 1;
}

int
omp_get_num_teams_dim (int dim)
{
  if (dim == 0)
    return omp_get_num_teams ();
  return 1;
}

int
omp_get_team_num (void)
{
  struct gomp_thread *thr = gomp_thread ();
  return thr->team_num;
}

int
omp_get_team_num_dim (int dim)
{
  if (dim == 0)
    return omp_get_team_num ();
  return 0;
}

ialias (omp_get_num_teams)
ialias (omp_get_num_teams_dim)
ialias (omp_get_team_num)
ialias (omp_get_team_num_dim)
