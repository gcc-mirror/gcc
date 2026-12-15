/* PR tree-optimization/126535 */
/* { dg-do run } */
/* { dg-options "-O2" } */
/* { dg-add-options ieee } */

/* a may be a NAN, so !(a <> b) says nothing about b.  */

__attribute__((noipa)) int
f (double a, double b)
{
  if (!__builtin_isgreaterequal (a, 0.0))
    if (!__builtin_islessgreater (a, b))
      return b >= 0.0;
  return -1;
}

int
main (void)
{
  if (f (__builtin_nan (""), 1.0) != 1)
    __builtin_abort ();
  return 0;
}
