/* { dg-require-effective-target arm_v8_3a_complex_neon_hw { target { aarch64*-*-* arm*-*-* } } } */
/* { dg-add-options arm_v8_3a_complex_neon } */
/* { dg-additional-options "-ffast-math" } */

/* The second operands are {(short) b[i], (short) b[i+1]} and
   {(signed char) b[i+1], (signed char) b[i]}, converted to float, which
   are not a complex value and its swapped lanes.  */

#include "../tree-vect.h"

#define N 64

__attribute__((noipa)) void
f (float *restrict d, float *restrict a, int *restrict b, int n)
{
  for (int i = 0; i < n; i += 2)
    {
      d[i] = a[i] * (short) b[i] - a[i + 1] * (signed char) b[i + 1];
      d[i + 1] = a[i] * (short) b[i + 1] + a[i + 1] * (signed char) b[i];
    }
}

/* The same in straight-line code, with unsigned and short.  */

__attribute__((noipa)) void
g (float *restrict d, float *restrict a, int *restrict b)
{
  d[0] = a[0] * (unsigned) b[0] - a[1] * (short) b[1];
  d[1] = a[0] * (unsigned) b[1] + a[1] * (short) b[0];
}

int
main (void)
{
  float a[N], d[N];
  int b[N];
  check_vect ();
  for (int i = 0; i < N; i++)
    {
      a[i] = i + 1;
      b[i] = 40000 + 3 * i;
    }
  f (d, a, b, N);
#pragma GCC novector
  for (int i = 0; i < N; i += 2)
    if (d[i] != a[i] * (short) b[i] - a[i + 1] * (signed char) b[i + 1]
	|| d[i + 1] != a[i] * (short) b[i + 1] + a[i + 1] * (signed char) b[i])
      __builtin_abort ();
  a[0] = 2;
  a[1] = 3;
  b[0] = 70000;
  b[1] = 40000;
  g (d, a, b);
  if (d[0] != 216608 || d[1] != 93392)
    __builtin_abort ();
  return 0;
}
