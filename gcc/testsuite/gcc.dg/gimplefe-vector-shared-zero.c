/* { dg-do run { target { aarch64*-*-* || s390_vx } } } */
/* { dg-options "-O2 -fgimple" } */
/* { dg-additional-options "-march=z13 -mzarch" { target s390*-*-* } } */

/* Keep two uses of the comparison.  A branch on an empty mask means
   no lane matches, not every lane matching the original comparison.  */

typedef int V __attribute__((vector_size(16)));
typedef V M __attribute__((vector_mask));
__attribute__((noipa))
int __GIMPLE (ssa, startwith ("isel"))
shared_mask (V a, V b, M *out)
{
  M q;
__BB(2):
  q_4 = a_2(D) > b_3(D);
  *out_5(D) = q_4;
  if (q_4 == _Literal (M) { 0, 0, 0, 0 })
    goto __BB4;
  else
    goto __BB3;
__BB(3):
  return 0;
__BB(4):
  return 1;
}
int
main (void)
{
  M out;
  V a = { 2, 2, 2, 2 }, b = { 1, 1, 1, 1 };
  if (shared_mask (a, b, &out) || !shared_mask (b, a, &out)
      || shared_mask ((V) { 0, 2, 0, 2 }, b, &out))
    __builtin_abort ();
  return 0;
}
