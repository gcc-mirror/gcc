/* Copyright (C) 2005-2026 Free Software Foundation, Inc.
   Contributed by Richard Henderson <rth@redhat.com>.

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

/* This file handles the SINGLE construct.  */

#include "libgomp.h"
#include "omp-tools.h"
#include "ompt.h"


/* This routine is called when first encountering a SINGLE construct that
   doesn't have a COPYPRIVATE clause.  Returns true if this is the thread
   that should execute the clause.  */

bool
GOMP_single_start (void)
{
#ifdef HAVE_SYNC_BUILTINS
  struct gomp_thread *thr = gomp_thread ();
  struct gomp_team *team = thr->ts.team;
  unsigned long single_count;

  if (__builtin_expect (team == NULL, 0))
    {
      __gomp::ompt::emit_work ({
	  .work_type = ompt_work_single_executor,
	  .endpoint = ompt_scope_beginend,
	  .parallel_data = nullptr,
	  .count = 1,
	});
      return true;
    }

  /* In SIMT mode a gomp_thread is a whole wavefront: one lane counts the
     construct and competes for it, and only that lane can win.  In a nested
     team each lane is a team of one, so every lane wins.  */
  if (GOMP_SIMT_LANE_TEAMS_P (thr->ts.level))
    return true;
  if (!FIRST_LANE_P)
    return false;

  single_count = thr->ts.single_count++;
  bool ret = __sync_bool_compare_and_swap (&team->single_count, single_count,
				       single_count + 1L);
  __gomp::ompt::emit_work ({
      .work_type = ret ? ompt_work_single_executor : ompt_work_single_other,
      .endpoint = ompt_scope_beginend,
      .count = 1,
    });

  return ret;

#else
  __gomp::ompt::set_return_addr_scope _;
  bool ret = gomp_work_share_start (0);
  if (ret)
    gomp_work_share_init_done ();
  gomp_work_share_end_nowait ();
  return ret;
#endif
}

/* OMPT variant enabled by -fopenmp-ompt.  */

bool
GOMP_single_start_with_end (void)
{
  struct gomp_thread *thr = gomp_thread ();
#ifdef HAVE_SYNC_BUILTINS
  struct gomp_team *team = thr->ts.team;
  unsigned long single_count;

  if (__builtin_expect (team == NULL, 0))
    {
      __gomp::ompt::emit_work ({
	  .work_type = ompt_work_single_executor,
	  .endpoint = ompt_scope_begin,
	  .parallel_data = nullptr,
	  .count = 1,
	});
      return true;
    }

  /* In SIMT mode a gomp_thread is a whole wavefront: one lane counts the
     construct and competes for it, and only that lane can win.  In a nested
     team each lane is a team of one, so every lane wins.  */
  if (GOMP_SIMT_LANE_TEAMS_P (thr->ts.level))
    return true;
  if (!FIRST_LANE_P)
    return false;

  single_count = thr->ts.single_count++;
  bool ret = __sync_bool_compare_and_swap (&team->single_count, single_count,
				       single_count + 1L);
  if (__gomp::ompt::active_p ())
    thr->task->ompt.with ([&] (auto i)
    {
      i->single_executor = ret;
    });
  __gomp::ompt::emit_work ({
      .work_type = ret ? ompt_work_single_executor : ompt_work_single_other,
      .endpoint = ompt_scope_begin,
      .count = 1,
    });
  return ret;
#else
  __gomp::ompt::set_return_addr_scope _;
  bool ret = gomp_work_share_start (0);
  if (ret)
    gomp_work_share_init_done ();
  gomp_work_share_end_nowait ();
  return ret;
#endif
}

/* Stub for OMPT callback enabled by -fopenmp-ompt.  */

void
GOMP_single_end (void)
{
  struct gomp_thread *thr = gomp_thread ();
  bool single_executor
    = __gomp::ompt::active_p ()
	? thr->task->ompt.with ([] (auto i) { return i->single_executor; })
	: false;
  __gomp::ompt::emit_work ({
      .work_type
      = single_executor ? ompt_work_single_executor : ompt_work_single_other,
      .endpoint = ompt_scope_end,
      .count = 1,
  });
}

/* This routine is called when first encountering a SINGLE construct that
   does have a COPYPRIVATE clause.  Returns NULL if this is the thread
   that should execute the clause; otherwise the return value is pointer
   given to GOMP_single_copy_end by the thread that did execute the clause.  */

void *
GOMP_single_copy_start (void)
{
  __gomp::ompt::set_return_addr_scope _;
  struct gomp_thread *thr = gomp_thread ();

  bool first;
  void *ret;

  first = gomp_work_share_start (0);
  
  if (first)
    {
      struct gomp_team *team = thr->ts.team;
      __gomp::ompt::emit_work ({
	  .work_type = ompt_work_single_executor,
	  .endpoint = ompt_scope_begin,
	  .parallel_data = (team
			    ? __gomp::ompt::team_parallel_data (team)
			    : nullptr),
	  .count = 1,
	});

      gomp_work_share_init_done ();
      ret = NULL;
    }
  else
    {
      struct gomp_team *team = thr->ts.team;
      __gomp::ompt::emit_work ({
	  .work_type = ompt_work_single_other,
	  .endpoint = ompt_scope_begin,
	  .parallel_data = (team
			    ? __gomp::ompt::team_parallel_data (team)
			    : nullptr),
	  .count = 1,
	});

      gomp_team_barrier_wait (&thr->ts.team->barrier);

      ret = thr->ts.work_share->copyprivate;
      __gomp::ompt::emit_work ({
	  .work_type = ompt_work_single_other,
	  .endpoint = ompt_scope_end,
	  .parallel_data = (team
			    ? __gomp::ompt::team_parallel_data (team)
			    : nullptr),
	  .count = 1,
	});
      gomp_work_share_end_nowait ();
    }

  return ret;
}

/* This routine is called when the thread that entered a SINGLE construct
   with a COPYPRIVATE clause gets to the end of the construct.  */

void
GOMP_single_copy_end (void *data)
{
  __gomp::ompt::set_return_addr_scope _;
  struct gomp_thread *thr = gomp_thread ();
  struct gomp_team *team = thr->ts.team;

  if (team != NULL)
    {
      thr->ts.work_share->copyprivate = data;
      gomp_team_barrier_wait (&team->barrier);
    }

  __gomp::ompt::emit_work ({
      .work_type = ompt_work_single_executor,
      .endpoint = ompt_scope_end,
      .parallel_data = team ? __gomp::ompt::team_parallel_data (team) : nullptr,
      .count = 1,
    });
  gomp_work_share_end_nowait ();
}

/* This routine is called by every thread at the end of a SINGLE construct
   with a COPYPRIVATE clause, when the construct was compiled for "simt"
   offload mode.  There GOMP_single_start chooses the thread that executes
   the body, because a lane can't wait for another lane of its own
   wavefront in GOMP_single_copy_start.  DATA is the copyout structure in
   the thread that executed the body, and NULL in every other thread.
   Returns NULL in the thread that executed the body, and its copyout
   structure in every other thread.  */

void *
GOMP_single_copy_wait (void *data)
{
  struct gomp_thread *thr = gomp_thread ();
  struct gomp_team *team = thr->ts.team;
  void *ret;

  if (team == NULL)
    return NULL;

  if (gomp_work_share_start (0))
    gomp_work_share_init_done ();

  if (data != NULL)
    thr->ts.work_share->copyprivate = data;
  gomp_team_barrier_wait (&team->barrier);

  ret = thr->ts.work_share->copyprivate;
  gomp_work_share_end_nowait ();
  return data != NULL ? NULL : ret;
}
