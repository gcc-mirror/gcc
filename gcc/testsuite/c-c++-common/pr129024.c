/* PR tree-optimization/129024 */
/* { dg-do run } */
/* { dg-require-effective-target fenv } */
/* { dg-require-effective-target hard_float } */
/* { dg-options "-O2 -frounding-math -fno-trapping-math" } */

#include <fenv.h>

[[gnu::noipa]] int
foo (long n)
{
  if (n < 0 || n > 16777217L) return -1;
  return (float) n < 16777218.0f;
}

[[gnu::noipa]] int
bar (long n)
{
  if (n > 0 || n < -16777217L) return -1;
  return (float) n > -16777218.0f;
}

[[gnu::noipa]] int
baz (long long n)
{
  if (n < 0 || n > 9007199254740993LL) return -1;
  return (double) n == 9007199254740994.0;
}

int
main ()
{
  fesetround (FE_UPWARD);
  int a = foo (16777217L), c = baz (9007199254740993LL);
  fesetround (FE_DOWNWARD);
  int b = bar (-16777217L);
  fesetround (FE_TONEAREST);
#if __FLT_MANT_DIG__ == 24 && __FLT_MAX_EXP__ == 128 && __FLT_EVAL_METHOD__ == 0
  if (a != 0 || b != 0)
    __builtin_abort ();
#endif
#if __DBL_MANT_DIG__ == 53 && __DBL_MAX_EXP__ == 1024 && __FLT_EVAL_METHOD__ == 0
  if (c != 1)
    __builtin_abort ();
#endif
}
