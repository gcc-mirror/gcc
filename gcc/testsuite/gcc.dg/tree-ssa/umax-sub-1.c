/* { dg-do compile } */
/* { dg-options "-O2 -fdump-tree-phiopt2-details -fdump-tree-optimized" } */

signed f1 (signed  x)
{
  if (x == 0)  return 0;
  unsigned y = x;
  y -= 1;
  x = y;
  return x;
}

/* { dg-final { scan-tree-dump "converted to straightline code" "phiopt2" } } */
/* { dg-final { scan-tree-dump-not "if " "optimized" } } */
