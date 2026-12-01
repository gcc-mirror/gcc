/* { dg-do compile } */
/* { dg-options "-O1 -fno-tree-forwprop -march=z13 -dp" } */
/* { dg-final { scan-assembler-times {\tlpgfr\t.*\*absdi2_sign\n} 1 } } */

/* Test that insn *absdi2_sign is not dead.  */

long
test (int a, int b)
{
  long s = a + b;
  return s < 0 ? -s : s;
}
