/* { dg-do compile } */
/* { dg-options "-march=x86-64-v3 -mavx10vpmldsabflydq -O2" } */
/* { dg-final { scan-assembler-times "vpmldsabflydq\[ \\t\]+\[^\{\n\]*%xmm\[0-9\]+\[^\n\r]*%xmm\[0-9\]+\[^\n\r]*%xmm\[0-9\]+(?:\n|\[ \\t\]+#)" 1 } } */
/* { dg-final { scan-assembler-times "vpmldsabflydq\[ \\t\]+\[^\{\n\]*%ymm\[0-9\]+\[^\n\r]*%ymm\[0-9\]+\[^\n\r]*%ymm\[0-9\]+(?:\n|\[ \\t\]+#)" 1 } } */
/* { dg-final { scan-assembler-times "vpmldsabflydq\[ \\t\]+\[^\{\n\]*%zmm\[0-9\]+\[^\n\r]*%zmm\[0-9\]+\[^\n\r]*%zmm\[0-9\]+(?:\n|\[ \\t\]+#)" 1 } } */

#include <immintrin.h>

volatile __m128i x1, x2, x3;
volatile __m256i y, y2, y3;
volatile __m512i z1, z2, z3;

void extern
avx10vpmldsabflydq_test (void)
{
  x1 = _mm_mldsabflydq_epi32 (x1, x2, x3, 1);
  y = _mm256_mldsabflydq_epi32 (y, y2, y3, 1);
  z1 = _mm512_mldsabflydq_epi32 (z1, z2, z3, 1);
}
