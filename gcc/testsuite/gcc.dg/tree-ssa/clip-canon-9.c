/* { dg-do compile } */
/* { dg-require-effective-target lp64 } */
/* { dg-options "-O2 -fdump-tree-optimized" } */

/* On LP64 unsigned long and unsigned long long are distinct types of the
   same precision, so the compare carries a real conversion.  With a signed
   x this is the clamp; clip-canon-11.c has the unsigned counterpart.  */

long
clip_signed (long x)
{
  unsigned long long t = x;
  long tt = ~x;
  tt >>= 63;
  tt &= 1023;
  if (t > 1023)
    return tt;
  return x;
}

/* { dg-final { scan-tree-dump-times "MIN_EXPR " 1 "optimized" } } */
/* { dg-final { scan-tree-dump-times "MAX_EXPR " 1 "optimized" } } */
