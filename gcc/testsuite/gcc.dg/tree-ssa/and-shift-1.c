/* { dg-do compile } */
/* { dg-options "-O2 -fdump-tree-phiopt2-details -fdump-tree-optimized" } */

int f(int a, int b, int c)
{
  if (a == 0)
    return 0;
  return a & (b >> c);
}

/* Here we can't make the shift unconditional without undefined behavior.  */

/* { dg-final { scan-tree-dump-not "converted to straightline code" "phiopt2" } } */
/* { dg-final { scan-tree-dump "if " "optimized" } } */
