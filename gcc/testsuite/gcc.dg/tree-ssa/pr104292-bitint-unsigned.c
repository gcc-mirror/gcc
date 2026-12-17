/* PR tree-optimization/104292 */
/* The addition of unsigned _BitInt(1) operands wraps modulo two.  */
/* { dg-do compile } */
/* { dg-require-effective-target bitint } */
/* { dg-options "-O1 -fdump-tree-optimized" } */

int
eq_zero (unsigned _BitInt(1) a, unsigned _BitInt(1) b)
{
  return a + b == 0;
}

/* The addition must remain because 1 + 1 wraps to zero for this type.  */
/* { dg-final { scan-tree-dump "\\+" "optimized" } } */
