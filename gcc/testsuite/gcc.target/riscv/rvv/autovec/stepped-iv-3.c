/* { dg-do run { target riscv_v } } */
/* { dg-additional-options "-std=c99 -O2 -fno-vect-cost-model -mrvv-max-lmul=m8 -mrvv-vector-bits=scalable" } */

/* Check the common-step and two-pattern expansions when vid wraps.  */

#define N 513

__attribute__ ((noipa)) static void
common_step (unsigned char *a, int n)
{
  unsigned char x = 3, y = 99;
  int i = 0;
  while (n-- > 0)
    {
      a[i++] = x;
      a[i++] = x;
      a[i++] = y;
      a[i++] = y;
      x++;
      y++;
    }
}

__attribute__ ((noipa)) static void
two_steps (unsigned char *a, int n)
{
  unsigned char x = 3, y = 4;
  int i = 0;
  while (n-- > 0)
    {
      a[i++] = x;
      a[i++] = y;
      x++;
      y += 3;
    }
}

int
main (void)
{
  unsigned char a[4 * N];
  common_step (a, N);
#pragma GCC novector
  for (int i = 0; i < 4 * N; ++i)
    if (a[i] != (unsigned char) (i / 4 + (i % 4 < 2 ? 3 : 99)))
      __builtin_abort ();
  two_steps (a, N);
#pragma GCC novector
  for (int i = 0; i < N; ++i)
    if (a[2 * i] != (unsigned char) (3 + i)
	|| a[2 * i + 1] != (unsigned char) (4 + 3 * i))
      __builtin_abort ();
  return 0;
}
