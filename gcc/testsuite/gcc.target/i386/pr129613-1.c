/* PR target/129613 */
/* { dg-do run } */
/* { dg-options "-O2 -mavx -mfpmath=sse -freciprocal-math" } */
/* { dg-require-effective-target avx } */

#include "avx-check.h"

typedef float v4sf __attribute__ ((vector_size (16)));
typedef float v8sf __attribute__ ((vector_size (32)));

v4sf
__attribute__ ((noipa))
foo (v4sf x)
{
  return (v4sf) { 1, 1, 1, 1 } / __builtin_ia32_sqrtps_nr (x);
}

v8sf
__attribute__ ((noipa))
bar (v8sf x)
{
  return (v8sf) { 1, 1, 1, 1, 1, 1, 1, 1 } / __builtin_ia32_sqrtps_nr256 (x);
}

static void
avx_test (void)
{
  v8sf x = { 0, 1, 4, 16, 64, 256, 1024, 4096 };
  float e[8] = { __builtin_inff (), 1, 0.5f, 0.25f,
		 0.125f, 0.0625f, 0.03125f, 0.015625f };
  v4sf r4 = foo ((v4sf) { x[0], x[1], x[2], x[3] });
  v8sf r8 = bar (x);

  for (int i = 0; i < 4; i++)
    if (r4[i] != e[i])
      abort ();

  for (int i = 0; i < 8; i++)
    if (r8[i] != e[i])
      abort ();
}
