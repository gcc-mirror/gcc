/* { dg-do compile } */
/* { dg-options "-O2 -fdump-tree-phiopt2-details -fdump-tree-optimized" } */

int f(int a, int b)
{
  if (a == 0)
    return 0;
  return a & __builtin_ctz(b);
}

int f1(int a, int b)
{
  if (a == 0)
    return 0;
  return a & __builtin_clz(b);
}

/* Here we can't make the call to ctz/clz unconditional without undefined behavior.  */

/* { dg-final { scan-tree-dump-not "converted to straightline code" "phiopt2" } } */
/* { dg-final { scan-tree-dump-times "if " 2 "optimized" } } */
