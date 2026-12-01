/* { dg-do run { target { ! ia32 } } } */
/* { dg-require-effective-target apxf } */
/* { dg-options "-O2 -mfpmath=387 -fno-trapping-math" } */

__attribute__ ((noipa, target ("apxf"))) int
f1 (double a, double b, int x)
{
  return x > 0 && a < b;
}

__attribute__ ((noipa, target ("apxf"))) int
f2 (long double a, long double b, int x)
{
  return x > 0 && a > b;
}

int
main (void)
{
  if (!__builtin_cpu_supports ("apxf"))
    return 0;

  volatile double n = __builtin_nan ("");
  volatile long double nl = __builtin_nanl ("");
  if (f1 (n, 1.0, 1) != 0)
    __builtin_abort ();
  if (f2 (nl, 1.0L, 1) != 0)
    __builtin_abort ();
  return 0;
}
