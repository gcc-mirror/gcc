/* { dg-do run { target aarch64_sve_hw } } */
/* { dg-options "-O2 -march=armv8-a+sve" } */

#include <arm_sve.h>

/* The test's governing predicate is the result of the first comparison.
   Merging must not make it use the predicate's previous value.  */
__attribute__((noipa)) int
first (svbool_t p, svint8_t a, svint8_t b)
{
  p = svcmpgt_s8 (p, a, b);
  return svptest_first (p, svcmpgt_s8 (p, a, b));
}

__attribute__((noipa)) int
last (svbool_t p, svint8_t a, svint8_t b)
{
  p = svcmpgt_s8 (p, a, b);
  return svptest_last (p, svcmpgt_s8 (p, a, b));
}

int
main (void)
{
  svbool_t p = svwhilelt_b8 (0, 2);
  svint8_t zero = svdup_s8 (0);
  if (!first (p, svindex_s8 (-1, 2), zero)
      || !last (p, svindex_s8 (1, -2), zero))
    __builtin_abort ();
  return 0;
}
