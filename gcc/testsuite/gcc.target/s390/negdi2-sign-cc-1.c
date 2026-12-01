/* { dg-do compile } */
/* { dg-options "-O1 -fwrapv -march=z13 -dp" } */
/* { dg-final { scan-assembler-times {\tlcgfr\t.*\*negdi2_sign_cc\n} 1 } } */

/* Test that insn *negdi2_sign_cc is not dead.  */

long
test (int a, int b, long *p)
{
  long s = a + b;
  long r = -s;
  long c = r < 0 ? 3 : 4;
  *p = r;
  return c;
}
