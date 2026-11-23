/* PR tree-optimization/125672 */
/* The later diamond reaches its join through an arm on the true path (f)
   or on the false path (g).  The debug binds of the arms hold only on
   their path and are reset.  A join with a third predecessor (h) is not
   a diamond.  */
/* { dg-do run } */
/* { dg-options "-O2 -g -fcompare-debug -fdump-tree-mergediam-details" } */

__attribute__ ((noipa)) int
f (int c, int d, int a, int b, int p, int q, int r, int s)
{
  int x = c > 0 ? a : b;
  int z = d > 0 ? r : s;
  int y = q, w = 0;
  if (c > 0)
    {
      y = p;
      w = 1;
    }
  return x * 100 + y * 10 + z;
}

__attribute__ ((noipa)) int
g (int c, int d, int a, int b, int p, int q, int r, int s)
{
  int x = c > 0 ? a : b;
  int z = d > 0 ? r : s;
  int y, v = 0;
  if (c > 0)
    y = p;
  else
    {
      y = q;
      v = 2;
    }
  return x * 100 + y * 10 + z;
}

__attribute__ ((noipa)) int
h (int c, int d, int a, int b, int p, int q, int r)
{
  int x = c > 0 ? a : b;
  int y;
  if (d)
    {
      y = r;
      goto J;
    }
  if (c > 0)
    y = p;
  else
    y = q;
 J:
  return x * 10 + y;
}

int
main (void)
{
  if (f (1, 1, 1, 2, 3, 4, 5, 6) != 135
      || f (0, 0, 1, 2, 3, 4, 5, 6) != 246
      || g (1, 1, 1, 2, 3, 4, 5, 6) != 135
      || g (0, 0, 1, 2, 3, 4, 5, 6) != 246
      || h (1, 1, 1, 2, 3, 4, 5) != 15
      || h (0, 1, 1, 2, 3, 4, 5) != 25
      || h (0, 0, 1, 2, 3, 4, 5) != 24)
    __builtin_abort ();
  return 0;
}

/* { dg-final { scan-tree-dump-times "Merging diamond" 2 "mergediam" } } */
/* { dg-final { scan-tree-dump-not "# DEBUG w => 1" "mergediam" } } */
/* { dg-final { scan-tree-dump "# DEBUG v => NULL" "mergediam" } } */
