/* { dg-require-effective-target arm_v8_3a_complex_neon_hw { target { aarch64*-*-* arm*-*-* } } } */
/* { dg-add-options arm_v8_3a_complex_neon } */
/* { dg-additional-options "-ffast-math" } */

/* The second operands are {max (b[i], k - c[i]), max (b[i+1], q - c[i+1])}
   and {max (b[i+1], q - c[i]), max (b[i], k - c[i+1])}, which are not a
   complex value and its swapped lanes: c is not swapped.  */

#include "../tree-vect.h"

#define N 64

__attribute__((noipa)) void
f (float *restrict d, float *restrict a, float *restrict b, float *restrict c,
   float k, float q, int n)
{
  for (int i = 0; i < n; i += 2)
    {
      d[i] = (a[i] * __builtin_fmaxf (b[i], k - c[i])
	      - a[i + 1] * __builtin_fmaxf (b[i + 1], q - c[i]));
      d[i + 1] = (a[i] * __builtin_fmaxf (b[i + 1], q - c[i + 1])
		  + a[i + 1] * __builtin_fmaxf (b[i], k - c[i + 1]));
    }
}

int
main (void)
{
  float a[N], b[N], c[N], d[N];
  check_vect ();
  for (int i = 0; i < N; i++)
    {
      a[i] = i + 1;
      b[i] = i % 3;
      c[i] = 1 << (i % 4);
    }
  f (d, a, b, c, 8, 16, N);
#pragma GCC novector
  for (int i = 0; i < N; i += 2)
    if (d[i] != (a[i] * __builtin_fmaxf (b[i], 8 - c[i])
		 - a[i + 1] * __builtin_fmaxf (b[i + 1], 16 - c[i]))
	|| d[i + 1] != (a[i] * __builtin_fmaxf (b[i + 1], 16 - c[i + 1])
			+ a[i + 1] * __builtin_fmaxf (b[i], 8 - c[i + 1])))
      __builtin_abort ();
  return 0;
}
