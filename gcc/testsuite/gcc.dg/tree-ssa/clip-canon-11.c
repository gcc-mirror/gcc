/* { dg-do compile } */
/* { dg-require-effective-target lp64 } */
/* { dg-options "-O2 -fdump-tree-optimized" } */

/* The complement spelling reads the sign of ~x, so x has to be signed: on an
   unsigned x the shift is logical and the mask is zero for every x, which is
   not a clamp.  On LP64 unsigned long and unsigned long long are distinct
   types of the same precision, so the compare carries a real conversion and
   every structural test of the pattern is satisfied -- only the signedness of
   x stops it.  */

unsigned long
clip_unsigned (unsigned long x)
{
  unsigned long long t = x;
  unsigned long tt = ~x;
  tt >>= 63;
  tt &= 1023;
  if (t > 1023)
    return tt;
  return x;
}

/* { dg-final { scan-tree-dump-not "MIN_EXPR |MAX_EXPR " "optimized" } } */
