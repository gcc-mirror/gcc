/* { dg-do compile } */
/* { dg-require-effective-target int32 } */
/* { dg-options "-O2 -fdump-tree-optimized" } */

int
clip_255 (int x)
{
  return (x & ~255) ? ((-x) >> 31 & 255) : x;
}

int
clip_1023 (int x)
{
  return (x & ~1023) ? ((-x) >> 31 & 1023) : x;
}

/* { dg-final { scan-tree-dump-times "MIN_EXPR " 2 "optimized" } } */
/* { dg-final { scan-tree-dump-times "MAX_EXPR " 2 "optimized" } } */
