/* PR tree-optimization/104292 */
/* Do not fold an addition when its operands are not known to be zero or one.
   This is a negative test for the zero-one-valued operand predicate.  */
/* { dg-do compile } */
/* { dg-options "-O1 -fdump-tree-optimized" } */

int
unknown_range_eq_zero (int a, int b)
{
  return a + b == 0;
}

/* The addition must remain because neither operand has a proven zero/one
   range.  */
/* { dg-final { scan-tree-dump "\\+" "optimized" } } */
