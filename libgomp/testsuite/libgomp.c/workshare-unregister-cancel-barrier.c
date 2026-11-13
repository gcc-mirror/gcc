/* { dg-do run { target linux_futex_waitv } } */
/* { dg-set-target-env-var GOMP_BARRIER_TYPE "flat" } */
/* { dg-set-target-env-var OMP_CANCELLATION "true" } */

#include <omp.h>

int
main ()
{
  int rounds = 10000;
  int threads = 4;
  if (!omp_get_cancellation ())
    return 77;
  omp_set_dynamic (0);
  for (int round = 0; round < rounds; ++round)
    {
      int sum = 0;
#pragma omp parallel num_threads(threads) shared(sum)
      {
#pragma omp for reduction(task, + : sum) schedule(static)
	for (int i = 0; i < threads; ++i)
	  sum += i;

	if (omp_get_thread_num () == 0)
	  {
#pragma omp cancel parallel
	  }
      }
      if (sum != threads * (threads - 1) / 2)
	__builtin_abort ();
    }
  return 0;
}
