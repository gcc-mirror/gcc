/* { dg-do compile } */
/* { dg-options "-O2 -march=z13 -dp" } */
/* { dg-final { scan-assembler-times {\tlngfr\t.*\*negabsdi2_sign\n} 1 } } */

/* Test that insn *negabsdi2_sign is not dead.  */

long
test (int a, int b, long *p)
{
  long s = a + b;
  long r = s < 0 ? s : -s;
  *p = r;
  return r == 0 ? 3 : 4;
}
