/* { dg-do run { target riscv_v } } */
/* { dg-additional-options "-std=c99 -O2 -fno-vect-cost-model -mrvv-max-lmul=m2 -mrvv-vector-bits=scalable" } */

/* Exercise eight interleaved induction variables with different steps.
   Check later iterations as well as the first two groups.  */

#define N 65

__attribute__ ((noipa)) static void
fill (int *a, int n)
{
  int x = 1, y = 1, i = 0;
  while (n-- > 0)
    {
      a[i++] = x;
      a[i++] = x;
      a[i++] = x;
      a[i++] = x;
      a[i++] = y;
      a[i++] = y;
      a[i++] = y;
      a[i++] = y;
      x += 2;
      y += 3;
    }
}

int
main (void)
{
  int a[8 * N];
  fill (a, N);
#pragma GCC novector
  for (int i = 0; i < 8 * N; ++i)
    if (a[i] != 1 + (i / 8) * (i % 8 < 4 ? 2 : 3))
      __builtin_abort ();
  return 0;
}
