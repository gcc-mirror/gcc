/* { dg-do compile { target ia32 } } */
/* { dg-options "-O2" } */

long long ext();

int foo()
{
  return ext() > 0xffe0000000000000ull;
}

/* { dg-final { scan-assembler "negl" } } */
/* { dg-final { scan-assembler "adcl" } } */
/* { dg-final { scan-assembler-not "xorl" } } */
/* { dg-final { scan-assembler-not "cmpl" } } */
/* { dg-final { scan-assembler-not "sbbl" } } */
