/* { dg-do compile } */
/* { dg-require-effective-target int32 } */
/* { dg-options "-O2 -fwrapv -fdump-tree-optimized" } */

/* ~x is defined everywhere, so wrapping arithmetic does not stop the
   complement spelling.  */

int
clip_not (int x)
{
  unsigned t = x;
  int tt = ~x;
  tt = tt >> 31;
  tt &= 1023;
  if (t > 1023)
    return tt;
  return x;
}

/* { dg-final { scan-tree-dump-times "MIN_EXPR " 1 "optimized" } } */
/* { dg-final { scan-tree-dump-times "MAX_EXPR " 1 "optimized" } } */
