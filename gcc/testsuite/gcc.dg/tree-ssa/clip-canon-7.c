/* { dg-do compile } */
/* { dg-require-effective-target int32 } */
/* { dg-options "-O2 -fdump-tree-phiopt1 -fdump-tree-optimized" } */

/* The second spelling of the sign splat, in the long form: the mask is
   computed before the branch, so the clip has to be recognized while the
   compare is still a branch.  This is av_clip_uintp2 in FFmpeg.  */

int
clip_not_gt (int x)
{
  unsigned t = x;
  int tt = ~x;
  tt = tt >> 31;
  tt &= 1023;
  if (t > 1023)
    return tt;
  return x;
}

int
clip_not_ge (int x)
{
  unsigned t = x;
  int tt = ~x;
  tt = tt >> 31;
  tt &= 1023;
  if (t >= 1024)
    return tt;
  return x;
}

/* A mask that is not 2**k - 1 clips just as well.  */
int
clip_not_odd (int x)
{
  unsigned t = x;
  int tt = ~x;
  tt = tt >> 31;
  tt &= 1000;
  if (t > 1000)
    return tt;
  return x;
}

/* The result type is the unsigned type of the range test rather than the
   type of x, which is what av_clip_uintp2 returns.  It is not reformed into
   a conditional expression until after phiopt1, hence the second dump.  */
unsigned
clip_not_unsigned_result (int x)
{
  unsigned t = x;
  int tt = ~x;
  tt = tt >> 31;
  tt &= 1023;
  if (t > 1023)
    return tt;
  return x;
}

/* The same, with the negation, to show the conversion is handled for both
   spellings.  */
unsigned
clip_neg_unsigned_result (int x)
{
  unsigned t = x;
  int tt = -x;
  tt = tt >> 31;
  tt &= 1023;
  if (t > 1023)
    return tt;
  return x;
}

/* { dg-final { scan-tree-dump-times "MIN_EXPR " 3 "phiopt1" } } */
/* { dg-final { scan-tree-dump-times "MAX_EXPR " 3 "phiopt1" } } */
/* { dg-final { scan-tree-dump-times "MIN_EXPR " 5 "optimized" } } */
/* { dg-final { scan-tree-dump-times "MAX_EXPR " 5 "optimized" } } */
