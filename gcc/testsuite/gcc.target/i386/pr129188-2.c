/* { dg-do run { target { ! ia32 } } } */
/* { dg-require-effective-target apxf } */
/* { dg-options "-O2" } */

__attribute__ ((noipa, target ("apxf"))) int
f1 (long double a, long double b, int x)
{
  return x > 0 && !__builtin_isgreaterequal (a, b);
}

__attribute__ ((noipa, target ("apxf"))) int
f2 (long double a, long double b, int x)
{
  return x > 0 && !__builtin_isgreater (a, b);
}

int
main (void)
{
  if (!__builtin_cpu_supports ("apxf"))
    return 0;

  volatile long double n = __builtin_nanl ("");
  if (f1 (n, 1.0L, 1) != 1)
    __builtin_abort ();
  if (f2 (n, 1.0L, 1) != 1)
    __builtin_abort ();
  return 0;
}
