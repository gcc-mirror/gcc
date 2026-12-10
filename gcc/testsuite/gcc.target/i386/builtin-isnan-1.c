/* { dg-do compile } */
/* { dg-options "-O2 -fsignaling-nans" } */

int foo(double x)
{
  return __builtin_isnan(x);
}

int bar(float x)
{
  return __builtin_isnan(x);
}

/* { dg-final { scan-assembler-not "ucomisd" } } */
/* { dg-final { scan-assembler-not "ucomiss" } } */
/* { dg-final { scan-assembler-not "fucomp" } } */
