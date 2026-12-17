/* PR tree-optimization/104292 */
/* Preserve signed wrapping for narrow _BitInt additions.  */
/* { dg-do compile } */
/* { dg-require-effective-target bitint } */
/* { dg-options "-O1 -fwrapv -fdump-tree-optimized" } */

_BitInt(2)
signed_bitint2_eq_zero_wrapv (_BitInt(2) a, _BitInt(2) b)
{
  a &= 1;
  b &= 1;
  return a + b == 0;
}

/* { dg-final { scan-tree-dump "\\+" "optimized" } } */
