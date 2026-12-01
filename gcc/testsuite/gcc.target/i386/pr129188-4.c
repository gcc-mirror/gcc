/* { dg-do compile { target { ! ia32 } } } */
/* { dg-options "-O2 -mapxf -mfpmath=sse,387" } */
/* { dg-final { scan-assembler-not "ctest" } } */

int
f1 (double a, double b, int x)
{
  return x > 0 && !__builtin_isgreaterequal (a, b);
}

int
f2 (float a, float b, int x)
{
  return x > 0 && !__builtin_isgreater (a, b);
}
