/* PR tree-optimization/128728 */
/* { dg-do compile } */
/* { dg-options "-O2 -fdump-tree-widening_mul-details" } */
/* { dg-skip-if "no multiply instructions" { pru-*-* } { "-mno-mul" } } */

/* The high half of a 16-bit product is not lowered to a longhand.  */

int
mulh16 (unsigned char a, unsigned char b)
{
  unsigned short p = (unsigned) a * b;
  return (unsigned char) (p >> 8);
}

/* { dg-final { scan-tree-dump-not "Lowered long-mul high-part chain" "widening_mul" } } */
