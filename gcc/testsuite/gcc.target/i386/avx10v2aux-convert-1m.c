/* The zero-masking vunpackb macros used when not optimizing must use a
   zero vector, not an undefined one, as the merge source, otherwise the
   masked-off elements contain garbage.  */
/* { dg-do compile } */
/* { dg-options "-mavx10v2aux -O0" } */
/* { dg-final { scan-assembler-times "vunpackb\[ \\t\]" 3 } } */
/* { dg-final { scan-assembler-times "vpxor\[ \\t\]+%xmm(\[0-9\]+), %xmm\\1, %xmm\\1" 3 } } */

#include <immintrin.h>

__m128i
avx10v2aux_vunpack_maskz_128 (__mmask16 m, __m128i x)
{
  return _mm_maskz_unpack_epi8 (m, x, 8);
}

__m256i
avx10v2aux_vunpack_maskz_256 (__mmask32 m, __m256i x)
{
  return _mm256_maskz_unpack_epi8 (m, x, 16);
}

__m512i
avx10v2aux_vunpack_maskz_512 (__mmask64 m, __m512i x)
{
  return _mm512_maskz_unpack_epi8 (m, x, 40);
}
