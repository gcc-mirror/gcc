/* PR target/123997 */
/* { dg-do compile } */
/* { dg-options "-Ofast -march=x86-64-v4" } */

/* { dg-final { scan-assembler-times "vmulpd\[ \\t\]+\[^\n\]*\\(\[^\n\]*%zmm\[0-9\]+\{%k\[1-7\]\}\{z\}" 1 } } */

#include <immintrin.h>

__m512d
f (const double *p, __mmask8 k, __m512d x)
{
  return _mm512_mul_pd (_mm512_maskz_loadu_pd (k, p), x);
}
