/* PR target/127499 */
/* { dg-do compile } */
/* { dg-options "-O0 -ftree-ter -mavx512f -masm=att" } */
/* { dg-final { scan-assembler-times "vmaxpd\[ \\t\]+\[^\{\n\]*%zmm\[0-9\]+\{%k\[1-7\]\}(?:\n|\[ \\t\]+#)" 1 } } */
/* { dg-final { scan-assembler-times "vminpd\[ \\t\]+\[^\{\n\]*%zmm\[0-9\]+\{%k\[1-7\]\}(?:\n|\[ \\t\]+#)" 1 } } */
/* { dg-final { scan-assembler-times "vmaxps\[ \\t\]+\[^\{\n\]*%zmm\[0-9\]+\{%k\[1-7\]\}(?:\n|\[ \\t\]+#)" 1 } } */
/* { dg-final { scan-assembler-times "vminps\[ \\t\]+\[^\{\n\]*%zmm\[0-9\]+\{%k\[1-7\]\}(?:\n|\[ \\t\]+#)" 1 } } */
/* { dg-final { scan-assembler-not "\\{sae\\}" } } */

#include <immintrin.h>

__m512d
max_pd (__m512i x, __m512i y, __m512d b, __m512d s, __mmask8 m)
{
  return _mm512_mask_max_round_pd (s, m, (__m512d) (x + y), b,
				   _MM_FROUND_CUR_DIRECTION);
}

__m512d
min_pd (__m512i x, __m512i y, __m512d b, __m512d s, __mmask8 m)
{
  return _mm512_mask_min_round_pd (s, m, (__m512d) (x + y), b,
				   _MM_FROUND_CUR_DIRECTION);
}

__m512
max_ps (__m512i x, __m512i y, __m512 b, __m512 s, __mmask16 m)
{
  return _mm512_mask_max_round_ps (s, m, (__m512) (x + y), b,
				   _MM_FROUND_CUR_DIRECTION);
}

__m512
min_ps (__m512i x, __m512i y, __m512 b, __m512 s, __mmask16 m)
{
  return _mm512_mask_min_round_ps (s, m, (__m512) (x + y), b,
				   _MM_FROUND_CUR_DIRECTION);
}
