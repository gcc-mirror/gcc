/* PR tree-optimization/125672 */
/* A diamond is merged only into a diamond of the same loop, and a diamond
   in an inner loop does not hide an outer diamond from a later one.  */
/* { dg-do compile } */
/* { dg-options "-O2 -fdump-tree-mergediam-details -fdump-tree-mergephi2" } */

int
f (int c, int n, int a, int b, int p, int q, int *out)
{
  int x = c > 0 ? a : b;
  for (int i = 0; i < n; ++i)
    {
      int y = c > 0 ? p : q;
      out[i] = x + y;
    }
  return x;
}

int
g (int c, int n, int a, int b, int p, int q, int r, int s, int *out)
{
  int x = c > 0 ? a : b;
  int i = 0;
  do
    {
      int y = c > 0 ? p : q;
      out[i] = y;
    }
  while (++i < n);
  int z = c > 0 ? r : s;
  return x + z;
}

/* All five diamonds reach the merge, and only z is merged
   into x.  */
/* { dg-final { scan-tree-dump-times "if \\(c_\[0-9\]+\\(D\\) > 0\\)" 5 "mergephi2" } } */
/* { dg-final { scan-tree-dump-times "Merging diamond" 1 "mergediam" } } */
