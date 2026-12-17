/* PR target/123997 */
/* { dg-do compile } */
/* { dg-options "-O2 -march=x86-64-v4" } */

/* 0.0 * x is -0.0 or NaN for some x, so without fast-math the masked
   load must not be folded into an unmasked FP multiply.  */
/* { dg-final { scan-assembler-not "vmulpd\[ \\t\]+\[^\n\]*\\(\[^\n\]*%zmm\[0-9\]+\{%k\[1-7\]\}\{z\}" } } */

#include <immintrin.h>

__m512d
f (const double *p, __mmask8 k, __m512d x)
{
  return _mm512_mul_pd (_mm512_maskz_loadu_pd (k, p), x);
}
