/* `gomp_work_share_end` uses a more detailed barrier interface.
   In the futex_waitv target the barrier "start" and "end" calls need to be
   specified to be of tasking barriers.  On other targets the "start" call is
   the same for tasking and non-tasking barriers.

   This testcase exercises `gomp_work_share_end` and makes it very likely that
   if the "start" call were not to the tasking start then the futex_waitv
   target would hang.  The mechanism would be that a thread relies on the
   primary thread performing tasks while in the barrier.  In the futex_waitv
   barrier implementation the primary thread waits in "start" until all other
   threads have arrived.  The tasking barrier "start" phase has the primary
   thread performing tasks while it waits, the non-tasking "start" does not
   perform tasks.   */
/* { dg-do run { target linux_futex_waitv } } */
/* { dg-set-target-env-var GOMP_BARRIER_TYPE "flat" } */
#include <omp.h>
#include <sched.h>
#include <stdlib.h>
#include <unistd.h>

static int claimed[2], done;

static void
need_primary (void)
{
  if (omp_get_thread_num () == 0)
    __atomic_store_n (&done, 1, __ATOMIC_RELEASE);
  else
    {
      /* If thread 1 takes this task, leave another for thread 0.  */
#pragma omp task
      need_primary ();
      while (!__atomic_load_n (&done, __ATOMIC_ACQUIRE))
	sched_yield ();
    }
}

int
main (void)
{
  omp_set_dynamic (0);
#pragma omp parallel num_threads(2)
  {
    int id = omp_get_thread_num ();
    /* Bail if environment isn't suitable for test.  */
    if (omp_get_num_threads () != 2)
      abort ();
#pragma omp for schedule(dynamic, 1)
    for (int i = 0; i < 2; ++i)
      {
	__atomic_store_n (&claimed[id], 1, __ATOMIC_RELEASE);
	while (!__atomic_load_n (&claimed[1 - id], __ATOMIC_ACQUIRE))
	  sched_yield ();
	if (id == 1)
	  {
	    /* Give thread 0 time to enter the loop's implicit barrier.  */
	    usleep (100000);
#pragma omp task
	    need_primary ();
	    while (!__atomic_load_n (&done, __ATOMIC_ACQUIRE))
	      sched_yield ();
	  }
      }
    /* Keep the worksharing barrier distinct from the parallel end barrier.  */
    if (!__atomic_load_n (&done, __ATOMIC_ACQUIRE))
      abort ();
  }
  return 0;
}
