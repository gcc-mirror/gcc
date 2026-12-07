/* { dg-require-effective-target arm_v8_3a_complex_neon_hw { target { aarch64*-*-* arm*-*-* } } } */
/* { dg-add-options arm_v8_3a_complex_neon } */
/* { dg-additional-options "-ffast-math" } */

/* The second operands are {b[i], b[i+1]} and {b[i+K+1], b[i+K]}, which
   are not a complex value and its swapped lanes.  */

#include "../tree-vect.h"

#define N 64
#define K 64

__attribute__((noipa)) void
f (float *restrict d, float *restrict a, float *restrict b, int n)
{
  for (int i = 0; i < n; i += 2)
    {
      d[i] = a[i] * b[i] - a[i + 1] * b[i + K + 1];
      d[i + 1] = a[i] * b[i + 1] + a[i + 1] * b[i + K];
    }
}

int
main (void)
{
  float a[N], b[N + K + 2], d[N];
  check_vect ();
  for (int i = 0; i < N; i++)
    a[i] = i + 1;
  for (int i = 0; i < N + K + 2; i++)
    b[i] = 3 * i + 1;
  f (d, a, b, N);
#pragma GCC novector
  for (int i = 0; i < N; i += 2)
    if (d[i] != a[i] * b[i] - a[i + 1] * b[i + K + 1]
	|| d[i + 1] != a[i] * b[i + 1] + a[i + 1] * b[i + K])
      __builtin_abort ();
  return 0;
}
