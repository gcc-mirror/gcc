/* PR tree-optimization/126535 */
/* { dg-do run } */
/* { dg-options "-O2 -lm" } */
/* { dg-add-options ieee } */

/* y may be a NAN, so !(x <> y) says nothing about x.  */

__attribute__((noipa)) int
g (double x, int i)
{
  double a = (double) ((i & 3) - 1);
  double y = __builtin_sqrt (a);

  if (__builtin_islessgreater (x, y))
    return 3;
  if (x > 100.0)
    return 1;
  return 2;
}

int
main (void)
{
  if (g (1e9, 0) != 1)
    __builtin_abort ();
  return 0;
}
