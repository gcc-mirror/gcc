/* { dg-do run { target { ! ia32 } } } */
/* { dg-require-effective-target apxf } */
/* { dg-require-effective-target avx10_2 } */
/* { dg-options "-O2" } */

__attribute__ ((noipa, target ("avx10.2,apxf"))) int
f1 (long double a, long double b, int x)
{
  return x > 0 && a == b;
}

__attribute__ ((noipa, target ("avx10.2,apxf"))) int
f2 (long double a, long double b, int x)
{
  return x > 0 && a != b;
}

int
main (void)
{
  if (!__builtin_cpu_supports ("apxf")
      || !__builtin_cpu_supports ("avx10.2"))
    return 0;

  volatile long double n = __builtin_nanl ("");
  if (f1 (n, 1.0L, 1) != 0)
    __builtin_abort ();
  if (f2 (n, 1.0L, 1) != 1)
    __builtin_abort ();
  return 0;
}
