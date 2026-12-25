/* PR target/129868 */
/* { dg-do compile } */
/* { dg-options "-O2 -fcf-protection=branch -masm=att" } */

#include <immintrin.h>

#ifdef __x86_64__
#define ENDBR 0xfa1e0ff3U
#else
#define ENDBR 0xfb1e0ff3U
#endif

/* The sbb immediate must not contain the ENDBR bytes.  */
unsigned int
foo (unsigned int x, unsigned int y)
{
  unsigned int d, r;
  unsigned char cf = _subborrow_u32 (0, x, y, &d);
  _subborrow_u32 (cf, d, ENDBR, &r);
  return r;
}

#ifdef __x86_64__
unsigned long long
bar (unsigned long long x, unsigned long long y)
{
  unsigned long long d, r;
  unsigned char cf = _subborrow_u64 (0, x, y, &d);
  _subborrow_u64 (cf, d, (unsigned long long) (int) ENDBR, &r);
  return r;
}
#endif

/* { dg-final { scan-assembler "sbbl" } } */
/* { dg-final { scan-assembler-not "sbbl\[ \\t\]+\\\$-81915917" { target ia32 } } } */
/* { dg-final { scan-assembler-not "sbb\[lq\]\[ \\t\]+\\\$-98693133" { target { ! ia32 } } } } */
