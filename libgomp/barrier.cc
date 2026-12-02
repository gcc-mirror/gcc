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

/* This file handles the BARRIER construct.  */

#include "libgomp.h"
#include "omp-tools.h"
#include "ompt.h"


/* Return OMPT sync region type for given GOMP barrier of KIND.  */

static ompt_sync_region_t
sync_region_for_barrier (int kind)
{
  switch (kind)
    {
    case GOMP_BARRIER_IMPLICIT_PARALLEL:
      return ompt_sync_region_barrier_implicit_parallel;
    case GOMP_BARRIER_IMPLICIT_WORKSHARE:
      return ompt_sync_region_barrier_implicit_workshare;
    case GOMP_BARRIER_EXPLICIT:
      return ompt_sync_region_barrier_explicit;
    default:
      __builtin_unreachable ();
    }
}

/* GOMP_barrier is no longer called by new code; it is only kept for
   backward compatibility. New code uses GOMP_barrier_ext.  */

void
GOMP_barrier (void)
{
  struct gomp_thread *thr = gomp_thread ();
  struct gomp_team *team = thr->ts.team;

  auto _ = __gomp::ompt::task_set_enter_frame_in_scope (thr->task);

  __gomp::ompt::emit_sync_region ({
      .kind = ompt_sync_region_barrier,
      .endpoint = ompt_scope_begin,
    });
  __gomp::ompt::emit_sync_region_wait ({
      .kind = ompt_sync_region_barrier,
      .endpoint = ompt_scope_begin,
    });

  /* It is legal to have orphaned barriers.  */
  if (team != NULL)
    gomp_team_barrier_wait (&team->barrier);

  __gomp::ompt::emit_sync_region_wait ({
      .kind = ompt_sync_region_barrier,
      .endpoint = ompt_scope_end,
    });
  __gomp::ompt::emit_sync_region ({
      .kind = ompt_sync_region_barrier,
      .endpoint = ompt_scope_end,
    });
}

void
GOMP_barrier_ext (int gomp_barrier_kind)
{
  struct gomp_thread *thr = gomp_thread ();
  struct gomp_team *team = thr->ts.team;
  auto kind = sync_region_for_barrier (gomp_barrier_kind);

  auto _ = __gomp::ompt::task_set_enter_frame_in_scope (thr->task);

  __gomp::ompt::emit_sync_region ({
      .kind = kind,
      .endpoint = ompt_scope_begin,
    });
  __gomp::ompt::emit_sync_region_wait ({
      .kind = kind,
      .endpoint = ompt_scope_begin,
    });

  /* It is legal to have orphaned barriers.  */
  if (team != NULL)
    gomp_team_barrier_wait (&team->barrier);

  __gomp::ompt::emit_sync_region_wait ({
      .kind = kind,
      .endpoint = ompt_scope_end,
    });
  __gomp::ompt::emit_sync_region ({
      .kind = kind,
      .endpoint = ompt_scope_end,
    });
}

/* GOMP_barrier_cancel is no longer called by new code; it is only kept for
   backward compatibility. New code uses GOMP_barrier_cancel_ext.  */

bool
GOMP_barrier_cancel (void)
{
  struct gomp_thread *thr = gomp_thread ();
  struct gomp_team *team = thr->ts.team;

  auto _ = __gomp::ompt::task_set_enter_frame_in_scope (thr->task);

  __gomp::ompt::emit_sync_region ({
      .kind = ompt_sync_region_barrier,
      .endpoint = ompt_scope_begin,
    });
  __gomp::ompt::emit_sync_region_wait ({
      .kind = ompt_sync_region_barrier,
      .endpoint = ompt_scope_begin
    });
  __gomp::ompt::emit_cancel ({
      .flags = ompt_cancel_detected | ompt_cancel_parallel,
    });

  /* The compiler transforms to barrier_cancel when it sees that the
     barrier is within a construct that can cancel.  Thus we should
     never have an orphaned cancellable barrier.  */
  bool ret = gomp_team_barrier_wait_cancel (&team->barrier);

  __gomp::ompt::emit_sync_region_wait ({
      .kind = ompt_sync_region_barrier,
      .endpoint = ompt_scope_end,
    });
  __gomp::ompt::emit_sync_region ({
      .kind = ompt_sync_region_barrier,
      .endpoint = ompt_scope_end,
    });
  return ret;
}

bool
GOMP_barrier_cancel_ext (int gomp_barrier_kind)
{
  struct gomp_thread *thr = gomp_thread ();
  struct gomp_team *team = thr->ts.team;
  auto kind = sync_region_for_barrier (gomp_barrier_kind);

  auto _ = __gomp::ompt::task_set_enter_frame_in_scope (thr->task);

  __gomp::ompt::emit_sync_region ({
      .kind = kind,
      .endpoint = ompt_scope_begin,
    });
  __gomp::ompt::emit_sync_region_wait ({
      .kind = kind,
      .endpoint = ompt_scope_begin,
    });

  /* The compiler transforms to barrier_cancel when it sees that the
     barrier is within a construct that can cancel.  Thus we should
     never have an orphaned cancellable barrier.  */
  bool ret = gomp_team_barrier_wait_cancel (&team->barrier);

  __gomp::ompt::emit_sync_region_wait ({
      .kind = kind,
      .endpoint = ompt_scope_end,
    });
  __gomp::ompt::emit_sync_region ({
      .kind = kind,
      .endpoint = ompt_scope_end,
    });

  return ret;
}
