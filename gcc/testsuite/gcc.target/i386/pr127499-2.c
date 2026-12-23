/* PR target/127499 */
/* { dg-do compile } */
/* { dg-options "-O0 -ftree-ter -mavx512fp16 -masm=att" } */
/* { dg-final { scan-assembler-times "vmaxph\[ \\t\]+\[^\{\n\]*%zmm\[0-9\]+\{%k\[1-7\]\}(?:\n|\[ \\t\]+#)" 1 } } */
/* { dg-final { scan-assembler-times "vminph\[ \\t\]+\[^\{\n\]*%zmm\[0-9\]+\{%k\[1-7\]\}(?:\n|\[ \\t\]+#)" 1 } } */
/* { dg-final { scan-assembler-not "\\{sae\\}" } } */

#include <immintrin.h>

__m512h
max_ph (__m512i x, __m512i y, __m512h b, __m512h s, __mmask32 m)
{
  return _mm512_mask_max_round_ph (s, m, (__m512h) (x + y), b,
				   _MM_FROUND_CUR_DIRECTION);
}

__m512h
min_ph (__m512i x, __m512i y, __m512h b, __m512h s, __mmask32 m)
{
  return _mm512_mask_min_round_ph (s, m, (__m512h) (x + y), b,
				   _MM_FROUND_CUR_DIRECTION);
}
