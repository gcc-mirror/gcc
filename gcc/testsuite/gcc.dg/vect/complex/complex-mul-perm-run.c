/* { dg-require-effective-target arm_v8_3a_complex_neon_hw { target { aarch64*-*-* arm*-*-* } } } */
/* { dg-add-options arm_v8_3a_complex_neon } */
/* { dg-additional-options "-ffast-math" } */

/* The second operands are {b[i] + k, b[i+1] - k} and {b[i+1] + k, b[i] - k},
   which are not a complex value and its swapped lanes.  */

#include "../tree-vect.h"

#define N 64

__attribute__((noipa)) void
f (float *restrict d, float *restrict a, float *restrict b, float k, int n)
{
  for (int i = 0; i < n; i += 2)
    {
      d[i] = a[i] * (b[i] + k) - a[i + 1] * (b[i + 1] + k);
      d[i + 1] = a[i] * (b[i + 1] - k) + a[i + 1] * (b[i] - k);
    }
}

int
main (void)
{
  float a[N], b[N], d[N];
  check_vect ();
  for (int i = 0; i < N; i++)
    {
      a[i] = i + 1;
      b[i] = 2 * i + 3;
    }
  f (d, a, b, 5, N);
#pragma GCC novector
  for (int i = 0; i < N; i += 2)
    if (d[i] != a[i] * (b[i] + 5) - a[i + 1] * (b[i + 1] + 5)
	|| d[i + 1] != a[i] * (b[i + 1] - 5) + a[i + 1] * (b[i] - 5))
      __builtin_abort ();
  return 0;
}
