/* { dg-do compile } */
/* { dg-options "-O2 -march=z13 -fdump-rtl-late_combine1" } */
/* { dg-final { scan-rtl-dump {\*cmpint_sign_cc} "late_combine1" } } */

/* Test that insn *cmpint_sign_cc is not dead.  The insn is split after reload
   so it does not show up in the assembly output.  */

long
test (const char *a, const char *b, long *p)
{
  long r = __builtin_memcmp (a, b, 100);
  long c = r < 0 ? 3 : 4;
  *p = r;
  return c;
}
