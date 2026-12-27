/* PR rtl-optimization/129963 */
/* { dg-do run } */
/* { dg-additional-options "-fno-tree-sink" } */

/* The division is always done, so it must not become y / k, which can trap
   (e.g. on mipsisa64r6) when j is not zero.  */

__attribute__ ((noipa)) long
f (long y, long j, long k)
{
  long q = y / (j + k);
  return j == 0 ? q : 0;
}

int
main (void)
{
  if (f (6, 3, 0) != 0 || f (6, 0, 3) != 2)
    __builtin_abort ();
  return 0;
}
