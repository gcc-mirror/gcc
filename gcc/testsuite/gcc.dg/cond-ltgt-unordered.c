/* { dg-do run } */
/* { dg-options "-O2 -fno-trapping-math" } */

__attribute__ ((noipa)) double
f1 (double a, double b)
{
  return __builtin_islessgreater (a, b) ? b : a;
}

__attribute__ ((noipa)) double
f2 (double a, double b)
{
  return __builtin_isunordered (a, b) || a == b ? a : b;
}

__attribute__ ((noipa)) float
f3 (float a, float b)
{
  return __builtin_islessgreater (a, b) ? b : a;
}

int
main ()
{
  double n = __builtin_nan ("");
  if (!__builtin_isnan (f1 (n, 1.0))
      || !__builtin_signbit (f1 (-0.0, 0.0))
      || !__builtin_isnan (f2 (n, 1.0))
      || !__builtin_signbit (f2 (-0.0, 0.0))
      || !__builtin_isnan (f3 (__builtin_nanf (""), 1.0f))
      || !__builtin_signbit (f3 (-0.0f, 0.0f)))
    __builtin_abort ();
  return 0;
}
