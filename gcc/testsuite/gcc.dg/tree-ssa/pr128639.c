/* PR tree-optimization/128639 */
/* { dg-do compile } */
/* { dg-options "-O2 -fdump-tree-tailr1-details" } */

int
f (int n, int d)
{
  if (!n)
    return 0;
  int r = f (n - 1, d);
  return r + 2 / d;
}

/* The trapping division must not be moved before the recursive call.  */
/* { dg-final { scan-tree-dump-not "Eliminated tail recursion" "tailr1" } } */
