/* { dg-do run } */
/* { dg-require-effective-target int32 } */
/* { dg-options "-O2 -fwrapv -fdump-tree-optimized" } */

/* With wrapping overflow -INT_MIN is INT_MIN, so the idiom yields 255 at
   INT_MIN where a clamp yields 0: the fold must not fire.  */
__attribute__ ((noipa)) int
idiom (int x)
{
  return (x & ~255) ? ((-x) >> 31 & 255) : x;
}

int
main (void)
{
  if (idiom (-__INT_MAX__ - 1) != 255)
    __builtin_abort ();
  return 0;
}

/* { dg-final { scan-tree-dump-not "MAX_EXPR |MIN_EXPR " "optimized" } } */
