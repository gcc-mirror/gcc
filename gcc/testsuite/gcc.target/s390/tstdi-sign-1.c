/* { dg-do compile } */
/* { dg-options "-O2 -march=z13 -dp" } */
/* { dg-final { scan-assembler-times {\tltgfr\t.*\*tstdi_sign/0} 1 } } */
/* { dg-final { scan-assembler-times {\tltgf\t.*\*tstdi_sign/1} 1 } } */

/* Test that insn *tstdi_sign is not dead.  */

long
test_ltgfr (long x, long *p)
{
  long r = (x << 32) >> 32;
  *p = r;
  return r == 0 ? 3 : 4;
}

long
test_ltgf (int *x)
{
  long r = *x;
  return r < 0 ? 3 : 4 + r;
}
