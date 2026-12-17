/* { dg-do compile } */
/* { dg-options "-O2 -fdump-tree-optimized" } */

unsigned
f1 (unsigned a, unsigned b)
{
  unsigned c = a > b ? a : b;
  if (c != 0)
    return c;
  return 0;
}

signed
f2 (signed a, signed b)
{
  a = __builtin_abs (a);
  b = __builtin_abs (b);
  signed c = a > b ? a : b;
  if (c)
    return c;
  return 0;
}

/* { dg-final { scan-tree-dump-times "MAX_EXPR" 2 "optimized" } } */
/* { dg-final { scan-tree-dump-not "if " "optimized" } } */
/* { dg-final { scan-tree-dump-not " \\| " "optimized" } } */
