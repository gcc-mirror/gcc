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

/* This is a generic implementation of the public OpenMP locking primitives in
   terms of internal gomp_mutex_t.  It is not meant to be compiled on its own.
   It is #include'd from config/{linux,nvptx}/lock.cc.  */

#include <string.h>
#include "libgomp.h"
#include "omp-tools.h"
#include "ompt.h"

/* The internal gomp_mutex_t and the external non-recursive omp_lock_t
   have the same form.  Re-use it.  */

void
gomp_init_lock_30 (omp_lock_t *lock)
{
  gomp_mutex_init (lock);
  __gomp::ompt::emit_lock_init ({
      .kind = ompt_mutex_lock,
      .hint = omp_sync_hint_none,
      .impl = ompt_mutex_impl_futex,
      .wait_id = (ompt_wait_id_t) (uintptr_t) lock,
    });
}

void
gomp_destroy_lock_30 (omp_lock_t *lock)
{
  gomp_mutex_destroy (lock);
  __gomp::ompt::emit_lock_destroy ({
      .kind = ompt_mutex_lock,
      .wait_id = (ompt_wait_id_t) (uintptr_t) lock,
    });
}

void
gomp_set_lock_30 (omp_lock_t *lock)
{
  __gomp::ompt::emit_mutex_acquire ({
      .kind = ompt_mutex_lock,
      .hint = omp_sync_hint_none,
      .impl = ompt_mutex_impl_futex,
      .wait_id = (ompt_wait_id_t) (uintptr_t) lock,
    });
  gomp_mutex_lock (lock);
  __gomp::ompt::emit_mutex_acquired ({
      .kind = ompt_mutex_lock,
      .wait_id = (ompt_wait_id_t) (uintptr_t) lock,
    });
}

void
gomp_unset_lock_30 (omp_lock_t *lock)
{
  gomp_mutex_unlock (lock);
  __gomp::ompt::emit_mutex_released ({
      .kind = ompt_mutex_lock,
      .wait_id = (ompt_wait_id_t) (uintptr_t) lock,
    });
}

int
gomp_test_lock_30 (omp_lock_t *lock)
{
  int oldval = 0;

  __gomp::ompt::emit_mutex_acquire ({
      .kind = ompt_mutex_test_lock,
      .hint = omp_sync_hint_none,
      .impl = ompt_mutex_impl_futex,
      .wait_id = (ompt_wait_id_t) (uintptr_t) lock,
    });

  int ret = __atomic_compare_exchange_n (lock, &oldval, 1, false,
				         MEMMODEL_ACQUIRE, MEMMODEL_RELAXED);
  if (ret)
    __gomp::ompt::emit_mutex_acquired ({
	.kind = ompt_mutex_test_lock,
	.wait_id = (ompt_wait_id_t) (uintptr_t) lock,
      });
  return ret;
}

void
gomp_init_nest_lock_30 (omp_nest_lock_t *lock)
{
  memset (lock, '\0', sizeof (*lock));
  __gomp::ompt::emit_lock_init ({
      .kind = ompt_mutex_nest_lock,
      .hint = omp_sync_hint_none,
      .impl = ompt_mutex_impl_futex,
      .wait_id = (ompt_wait_id_t) (uintptr_t) lock,
    });
}

void
gomp_destroy_nest_lock_30 (omp_nest_lock_t *lock)
{
  __gomp::ompt::emit_lock_destroy ({
      .kind = ompt_mutex_nest_lock,
      .wait_id = (ompt_wait_id_t) (uintptr_t) lock,
    });
}

void
gomp_set_nest_lock_30 (omp_nest_lock_t *lock)
{
  __gomp::ompt::emit_mutex_acquire ({
      .kind = ompt_mutex_nest_lock,
      .hint = omp_sync_hint_none,
      .impl = ompt_mutex_impl_futex,
      .wait_id = (ompt_wait_id_t) (uintptr_t) lock,
    });
  void *me = gomp_icv (true);

  if (lock->owner != me)
    {
      gomp_mutex_lock (&lock->lock);
      __gomp::ompt::emit_mutex_acquired ({
	  .kind = ompt_mutex_nest_lock,
	  .wait_id = (ompt_wait_id_t) (uintptr_t) lock,
	});
      lock->owner = me;
    }
  else
    __gomp::ompt::emit_nest_lock ({
	.endpoint = ompt_scope_begin,
	.wait_id = (ompt_wait_id_t) (uintptr_t) lock,
      });

  lock->count++;
}

void
gomp_unset_nest_lock_30 (omp_nest_lock_t *lock)
{
  if (--lock->count == 0)
    {
      lock->owner = NULL;
      gomp_mutex_unlock (&lock->lock);
      __gomp::ompt::emit_mutex_released ({
	  .kind = ompt_mutex_nest_lock,
	  .wait_id = (ompt_wait_id_t) (uintptr_t) lock,
	});
    }
  else
    __gomp::ompt::emit_nest_lock ({
	.endpoint = ompt_scope_end,
	.wait_id = (ompt_wait_id_t) (uintptr_t) lock,
      });
}

int
gomp_test_nest_lock_30 (omp_nest_lock_t *lock)
{
  __gomp::ompt::emit_mutex_acquire ({
      .kind = ompt_mutex_test_nest_lock,
      .hint = omp_sync_hint_none,
      .impl = ompt_mutex_impl_futex,
      .wait_id = (ompt_wait_id_t) (uintptr_t) lock,
    });
  void *me = gomp_icv (true);
  int oldval;

  if (lock->owner == me) {
    ++lock->count;
    __gomp::ompt::emit_nest_lock ({
	.endpoint = ompt_scope_begin,
	.wait_id = (ompt_wait_id_t) (uintptr_t) lock,
      });
    return lock->count;
  }

  oldval = 0;
  if (__atomic_compare_exchange_n (&lock->lock, &oldval, 1, false,
				   MEMMODEL_ACQUIRE, MEMMODEL_RELAXED))
    {
      lock->owner = me;
      lock->count = 1;
      __gomp::ompt::emit_mutex_acquired ({
	  .kind = ompt_mutex_test_nest_lock,
	  .wait_id = (ompt_wait_id_t) (uintptr_t) lock,
	});
      return 1;
    }

  return 0;
}
