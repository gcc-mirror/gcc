/* { dg-do run } */
/* { dg-options "-O2 -ffinite-math-only" } */

__attribute__ ((noipa)) double
f1 (double a, double b)
{
  return a == b ? b : a;
}

__attribute__ ((noipa)) double
f2 (double a, double b)
{
  return a != b ? a : b;
}

__attribute__ ((noipa)) float
f3 (float a, float b)
{
  return a == b ? b : a;
}

int
main ()
{
  if (__builtin_signbit (f1 (-0.0, 0.0))
      || __builtin_signbit (f2 (-0.0, 0.0))
      || __builtin_signbit (f3 (-0.0f, 0.0f)))
    __builtin_abort ();
  return 0;
}
