/* { dg-do compile } */
/* { dg-options "-O2 -fgimple -march=armv8-a+sve -fdump-tree-isel" } */

/* Lowering a same-type predicate select must leave the comparison visible
   to the conditional-comparison matcher.  */
typedef int V __attribute__ ((vector_size (16)));
typedef V M __attribute__ ((vector_mask));

M __GIMPLE (ssa, startwith ("isel"))
f (V a, V b, M mask)
{
  M cmp;
  M result;
__BB(2):
  cmp_4 = a_2(D) > b_3(D);
  result_6 = cmp_4 ? mask_5(D) : _Literal (M) { 0, 0, 0, 0 };
  return result_6;
}

/* { dg-final { scan-tree-dump-not "VIEW_CONVERT_EXPR" "isel" } } */
