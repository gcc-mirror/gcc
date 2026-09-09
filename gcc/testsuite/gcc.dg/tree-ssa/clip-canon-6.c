/* { dg-do compile } */
/* { dg-require-effective-target int32 } */
/* { dg-options "-O2 -fdump-tree-phiopt1" } */

/* X & 255 tests the bits the idiom keeps, not the ones it saturates on:
   at X == 256 it is zero, so this returns 256 where a clip returns 255.  */
int
not_a_clip_bit_and (int x)
{
  int t = x & 255;
  int tt = -x;
  tt = tt >> 31;
  tt &= 255;
  if (t)
    return tt;
  return x;
}

/* The arms the other way round: this returns 255 for X == 100.  */
int
not_a_clip_inverted (int x)
{
  unsigned t = x;
  int tt = -x;
  tt = tt >> 31;
  tt &= 255;
  if (t < 255)
    return tt;
  return x;
}

/* { dg-final { scan-tree-dump-not "MIN_EXPR |MAX_EXPR " "phiopt1" } } */
/* { dg-final { scan-tree-dump-times "PHI <" 2 "phiopt1" } } */
