/* { dg-do compile } */
/* { dg-options "-O1 -fno-tree-forwprop -march=z13 -dp" } */
/* { dg-final { scan-assembler-times {\tlpgfr\t.*\*absdi2_sign_cc\n} 1 } } */

/* Test that insn *absdi2_sign_cc is not dead.  */

long
test (int a, int b, long *p)
{
  long s = a + b;
  long r = s < 0 ? -s : s;
  long c = r == 0 ? 3 : 4;
  *p = r;
  return c;
}
