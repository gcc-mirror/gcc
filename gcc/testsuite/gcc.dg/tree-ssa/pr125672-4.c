/* PR tree-optimization/125672 */
/* A PHI moved above an intervening range guard must not retain the range
   information that was derived at its original definition.  */
/* { dg-do compile } */
/* { dg-options "-O2 -fdump-tree-evrp-details -fdump-tree-mergediam-details -fdump-tree-vrp1-details" } */

int
f (int c, int x)
{
  int first;
  if (c > 0)
    first = 1;
  else
    first = 2;

  if ((unsigned int) x > 10)
    return first;

  int moved;
  if (c > 0)
    moved = x;
  else
    moved = 100;

  return first + moved;
}

/* { dg-final { scan-tree-dump-times "Merging diamond" 1 "mergediam" } } */
/* { dg-final { scan-tree-dump "Global Exported: moved_.* = .*int .0, 10..100, 100." "evrp" } } */
/* { dg-final { scan-tree-dump-not "moved_.* *: .*int .0, 10..100, 100." "vrp1" } } */
