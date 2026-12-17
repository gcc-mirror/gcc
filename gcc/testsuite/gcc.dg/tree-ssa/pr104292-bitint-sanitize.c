/* PR tree-optimization/104292 */
/* Preserve signed overflow sanitization for narrow _BitInt additions.  */
/* { dg-do compile } */
/* { dg-require-effective-target bitint } */
/* { dg-options "-O1 -fsanitize=signed-integer-overflow -fdump-tree-optimized" } */

_BitInt(2)
signed_bitint2_eq_zero_sanitize (_BitInt(2) a, _BitInt(2) b)
{
  return ((_BitInt(2)) (a & 1)
	  + (_BitInt(2)) (b & 1)) == 0;
}

/* { dg-final { scan-tree-dump "UBSAN_CHECK_ADD" "optimized" } } */
