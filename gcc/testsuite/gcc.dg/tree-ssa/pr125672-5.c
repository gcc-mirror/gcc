/* PR tree-optimization/125672 */
/* A diamond on the inverse of a dominating condition is merged with its
   PHI arguments swapped.  With NaNs the inverse of a < b is not a >= b.  */
/* { dg-do run } */
/* { dg-options "-O2 -fdump-tree-mergediam-details" } */
/* { dg-add-options ieee } */

__attribute__ ((noipa)) int
f (int a, int b, int p, int q, int r, int s, int *o)
{
  int x = a < b ? p : q;
  *o = r > 0 ? q : p;
  int y = a >= b ? r : s;
  return x * 16 + y;
}

__attribute__ ((noipa)) int
g (float a, float b, int p, int q, int r, int s, int *o)
{
  int x = a < b ? p : q;
  *o = r > 0 ? q : p;
  int y = a >= b ? r : s;
  return x * 16 + y;
}

int
main (void)
{
  int o;
  if (f (1, 2, 1, 2, 3, 4, &o) != 1 * 16 + 4 || o != 2)
    __builtin_abort ();
  if (f (2, 1, 1, 2, 3, 4, &o) != 2 * 16 + 3)
    __builtin_abort ();
  if (g (1.0f, 2.0f, 1, 2, 3, 4, &o) != 1 * 16 + 4)
    __builtin_abort ();
  if (g (2.0f, 1.0f, 1, 2, 3, 4, &o) != 2 * 16 + 3)
    __builtin_abort ();
  if (g (__builtin_nanf (""), 1.0f, 1, 2, 3, 4, &o) != 2 * 16 + 4)
    __builtin_abort ();
  return 0;
}

/* { dg-final { scan-tree-dump-times "Merging diamond" 1 "mergediam" } } */
