/* { dg-do compile } */
/* { dg-options "-O2 -fdump-tree-phiopt2-details -fdump-tree-optimized" } */

/* PR tree-optimization/127166 */

unsigned char clip(int x)
{
  unsigned u;
  unsigned char r;
  u = x;
  r = x;
  if (u > 255)
  {
    int n = -x;
    int s = n >> (sizeof(int)*8 - 1);
    r = s;
  }
  return r;
}


/* { dg-final { scan-tree-dump "converted to straightline code" "phiopt2" } } */
/* { dg-final { scan-tree-dump "MAX_EXPR" "phiopt2" } } */
/* { dg-final { scan-tree-dump "MIN_EXPR" "phiopt2" } } */
/* { dg-final { scan-tree-dump-not "if " "optimized" } } */
