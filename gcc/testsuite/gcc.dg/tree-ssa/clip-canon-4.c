/* { dg-do compile } */
/* { dg-require-effective-target int32 } */
/* { dg-options "-O2 -fsanitize=signed-integer-overflow" } */
/* { dg-additional-options "-fdump-tree-optimized" } */

/* Keep the negation conditional so that it is checked at runtime.  */
int
clip_sanitized (int x)
{
  return (x & ~255) ? ((-x) >> 31 & 255) : x;
}

/* An unsigned negation wraps, so this is not a clip.  */
unsigned int
clip_unsigned (unsigned int x)
{
  return (x & ~255u) ? ((-x) >> 31 & 255u) : x;
}

/* { dg-final { scan-tree-dump-not "MAX_EXPR |MIN_EXPR " "optimized" } } */
/* { dg-final { scan-tree-dump {\.UBSAN_CHECK_SUB} "optimized" } } */
