/* { dg-do run } */
/* { dg-options "-O3 -fopenmp-simd -fno-vect-cost-model -march=armv8-a" } */

/* A SIMD clone's writes must not reach iterations after the early exit,
   even though the call has no vectorizer data reference.  */
#pragma omp declare simd simdlen(4) notinbranch linear(p:1)
__attribute__((noinline, nothrow)) void
zap (int *p, int x)
{
  *p = x & 1;
}

__attribute__((noipa)) int
f (int *a)
{
  a = __builtin_assume_aligned (a, 16);
  int x = 0;
#pragma GCC ivdep
  for (unsigned i = 0; i < 16; ++i)
    {
      x = a[i];
      zap (a + i, x);
      if (x != 0)
	break;
    }
  return x;
}

__attribute__((noipa)) int
g (int *a)
{
  a = __builtin_assume_aligned (a, 16);
  int x = 0;
#pragma GCC ivdep
  for (unsigned i = 0; i < 16; ++i)
    {
      x = a[i];
      if (x != 0)
	break;
      zap (a + i, x);
    }
  return x;
}

int
main (void)
{
  int a[16] __attribute__((aligned (16))) = {2, 4, 6, 8};
  int b[16] __attribute__((aligned (16))) = {2, 4, 6, 8};
  if (f (a) != 2 || a[0] != 0 || a[1] != 4
      || a[2] != 6 || a[3] != 8
      || g (b) != 2 || b[0] != 2 || b[1] != 4
      || b[2] != 6 || b[3] != 8)
    __builtin_abort ();
  return 0;
}
