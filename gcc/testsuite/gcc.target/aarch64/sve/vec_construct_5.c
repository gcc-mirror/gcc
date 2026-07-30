/* { dg-do compile } */
/* { dg-options "-O2 -ftree-slp-vectorize --param=aarch64-autovec-preference=sve-only" } */

/* Test that a group of stores of 8 elements derived from lane extractions is
   vectorized by constructing a vector and storing it.  Since there are no
   GPR-to-SIMD register transfers, there is no need to charge additional costs
   for them.  Only one vector store instruction is required instead of 8.  This
   is a test for over-restriction of an exemption from usual GPR-to-SIMD costs
   to reductions (in case lane extraction is not treated as a reduction).
 */
#include <arm_sve.h>

struct S
{
  char a, b, c, d, e, f, g, h;
} s;

void
foo (svint8_t src0, svint8_t src1, svint8_t src2, svint8_t src3, svint8_t src4,
     svint8_t src5, svint8_t src6, svint8_t src7, svbool_t p)
{
  s.a = svlastb_s8 (p, src0);
  s.b = svlastb_s8 (p, src1);
  s.c = svlastb_s8 (p, src2);
  s.d = svlastb_s8 (p, src3);
  s.e = svlastb_s8 (p, src4);
  s.f = svlastb_s8 (p, src5);
  s.g = svlastb_s8 (p, src6);
  s.h = svlastb_s8 (p, src7);
}

/* { dg-final { scan-assembler-times {\tinsr\tz[0-9]+\.h, h[0-9]+\n} 7 } } */
/* { dg-final { scan-assembler-times {\tst1b\tz[0-9]+\.h, p[0-9]+, \[x[0-9]+\]\n} 1 } } */

/* { dg-final { scan-assembler-not {\tstr\tb[0-9]+, } } } */
/* { dg-final { scan-assembler-not {\tstrb\tw[0-9]+, } } } */
