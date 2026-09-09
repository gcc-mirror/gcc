/* { dg-do compile } */
/* { dg-require-effective-target int32 } */
/* { dg-options "-O2 -fdump-tree-phiopt1" } */

/* The long form of the idiom: the mask is computed before the branch, so
   the clip has to be recognized while the compare is still a branch.  */

int
clip_gt (int x)
{
  unsigned t = x;
  int tt = -x;
  tt = tt >> 31;
  tt &= 255;
  if (t > 255)
    return tt;
  return x;
}

int
clip_ge (int x)
{
  unsigned t = x;
  int tt = -x;
  tt = tt >> 31;
  tt &= 255;
  if (t >= 255)
    return tt;
  return x;
}

int
clip_le (int x)
{
  unsigned t = x;
  int tt = -x;
  tt = tt >> 31;
  tt &= 255;
  if (t <= 255)
    return x;
  return tt;
}

int
clip_lt (int x)
{
  unsigned t = x;
  int tt = -x;
  tt = tt >> 31;
  tt &= 255;
  if (t < 255)
    return x;
  return tt;
}

int
clip_bit_and (int x)
{
  int t = x & ~255;
  int tt = -x;
  tt = tt >> 31;
  tt &= 255;
  if (t)
    return tt;
  return x;
}

/* { dg-final { scan-tree-dump-times "MIN_EXPR " 5 "phiopt1" } } */
/* { dg-final { scan-tree-dump-times "MAX_EXPR " 5 "phiopt1" } } */
/* { dg-final { scan-tree-dump-not "PHI <" "phiopt1" } } */
