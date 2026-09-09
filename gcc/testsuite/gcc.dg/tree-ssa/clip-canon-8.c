/* { dg-do compile } */
/* { dg-require-effective-target int32 } */
/* { dg-options "-O2 -fwrapv -fdump-tree-optimized" } */

/* With wrapping arithmetic -x is defined at the minimum and does not splat
   the sign there, so the negation spelling must not be recognized.  */

int
clip_neg (int x)
{
  unsigned t = x;
  int tt = -x;
  tt = tt >> 31;
  tt &= 1023;
  if (t > 1023)
    return tt;
  return x;
}

/* { dg-final { scan-tree-dump-not "MIN_EXPR |MAX_EXPR " "optimized" } } */
