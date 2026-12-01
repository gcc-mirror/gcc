/* PR target/129189 */
/* { dg-do run } */
/* { dg-options "-O2 -fgimple -mavx512fp16" } */
/* { dg-require-effective-target avx512fp16 } */

/* As pr129189-1.c, for _Float16.  */

#define AVX512FP16
#include "avx512-check.h"

_Float16 __GIMPLE (ssa,startwith("expand")) __attribute__((noipa))
h (_Float16 x)
{
  _Float16 t1;
  _Float16 t2;
  _Float16 t3;
  __BB(2):
  t1 = __ABS x_1(D);
  t2 = -t1;
  t3 = -t2;
  return t3;
}

static void
test_512 (void)
{
  if (h (3.5f16) != 3.5f16 || h (-3.5f16) != 3.5f16)
    abort ();
}
