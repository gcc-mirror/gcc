/* { dg-do compile } */
/* { dg-options "-mavx10.3 -fno-fuse-ops-with-volatile-access -O2" } */
/* { dg-final { scan-assembler-times "vpunpckhbw\[ \\t\]+\[^\{\n\]*%xmm\[0-9\]+\[^\n\]*%xmm\[0-9\]+\[^\n\]*%xmm\[0-9\]+(?:\n|\[ \\t\]+#)"  1 } } */
/* { dg-final { scan-assembler-times "vpunpckhbw\[ \\t\]+\[^\{\n\]*%xmm\[0-9\]+\[^\n\]*%xmm\[0-9\]+\[^\n\]*%xmm\[0-9\]+\{%k\[1-7\]\}(?:\n|\[ \\t\]+#)" 1  } } */
/* { dg-final { scan-assembler-times "vpunpckhbw\[ \\t\]+\[^\{\n\]*%xmm\[0-9\]+\[^\n\]*%xmm\[0-9\]+\[^\n\]*%xmm\[0-9\]+\{%k\[1-7\]\}\{z\}(?:\n|\[ \\t\]+#)" 1  } } */
/* { dg-final { scan-assembler-times "vpinterleavehb\[ \\t\]+\[^\{\n\]*%ymm\[0-9\]+\[^\n\]*%ymm\[0-9\]+\[^\n\]*%ymm\[0-9\]+(?:\n|\[ \\t\]+#)"  1  } } */
/* { dg-final { scan-assembler-times "vpinterleavehb\[ \\t\]+\[^\{\n\]*%ymm\[0-9\]+\[^\n\]*%ymm\[0-9\]+\[^\n\]*%ymm\[0-9\]+\{%k\[1-7\]\}(?:\n|\[ \\t\]+#)" 1  } } */
/* { dg-final { scan-assembler-times "vpinterleavehb\[ \\t\]+\[^\{\n\]*%ymm\[0-9\]+\[^\n\]*%ymm\[0-9\]+\[^\n\]*%ymm\[0-9\]+\{%k\[1-7\]\}\{z\}(?:\n|\[ \\t\]+#)" 1  } } */
/* { dg-final { scan-assembler-times "vpinterleavehb\[ \\t\]+\[^\{\n\]*%zmm\[0-9\]+\[^\n\]*%zmm\[0-9\]+\[^\n\]*%zmm\[0-9\]+(?:\n|\[ \\t\]+#)"  1  } } */
/* { dg-final { scan-assembler-times "vpinterleavehb\[ \\t\]+\[^\{\n\]*%zmm\[0-9\]+\[^\n\]*%zmm\[0-9\]+\[^\n\]*%zmm\[0-9\]+\{%k\[1-7\]\}(?:\n|\[ \\t\]+#)" 1  } } */
/* { dg-final { scan-assembler-times "vpinterleavehb\[ \\t\]+\[^\{\n\]*%zmm\[0-9\]+\[^\n\]*%zmm\[0-9\]+\[^\n\]*%zmm\[0-9\]+\{%k\[1-7\]\}\{z\}(?:\n|\[ \\t\]+#)" 1  } } */
/* { dg-final { scan-assembler-times "vpunpcklbw\[ \\t\]+\[^\{\n\]*%xmm\[0-9\]+\[^\n\]*%xmm\[0-9\]+\[^\n\]*%xmm\[0-9\]+(?:\n|\[ \\t\]+#)"  1  } } */
/* { dg-final { scan-assembler-times "vpunpcklbw\[ \\t\]+\[^\{\n\]*%xmm\[0-9\]+\[^\n\]*%xmm\[0-9\]+\[^\n\]*%xmm\[0-9\]+\{%k\[1-7\]\}(?:\n|\[ \\t\]+#)" 1  } } */
/* { dg-final { scan-assembler-times "vpunpcklbw\[ \\t\]+\[^\{\n\]*%xmm\[0-9\]+\[^\n\]*%xmm\[0-9\]+\[^\n\]*%xmm\[0-9\]+\{%k\[1-7\]\}\{z\}(?:\n|\[ \\t\]+#)" 1  } } */
/* { dg-final { scan-assembler-times "vpinterleavelb\[ \\t\]+\[^\{\n\]*%ymm\[0-9\]+\[^\n\]*%ymm\[0-9\]+\[^\n\]*%ymm\[0-9\]+(?:\n|\[ \\t\]+#)"  1  } } */
/* { dg-final { scan-assembler-times "vpinterleavelb\[ \\t\]+\[^\{\n\]*%ymm\[0-9\]+\[^\n\]*%ymm\[0-9\]+\[^\n\]*%ymm\[0-9\]+\{%k\[1-7\]\}(?:\n|\[ \\t\]+#)" 1  } } */
/* { dg-final { scan-assembler-times "vpinterleavelb\[ \\t\]+\[^\{\n\]*%ymm\[0-9\]+\[^\n\]*%ymm\[0-9\]+\[^\n\]*%ymm\[0-9\]+\{%k\[1-7\]\}\{z\}(?:\n|\[ \\t\]+#)" 1  } } */
/* { dg-final { scan-assembler-times "vpinterleavelb\[ \\t\]+\[^\{\n\]*%zmm\[0-9\]+\[^\n\]*%zmm\[0-9\]+\[^\n\]*%zmm\[0-9\]+(?:\n|\[ \\t\]+#)"  1  } } */
/* { dg-final { scan-assembler-times "vpinterleavelb\[ \\t\]+\[^\{\n\]*%zmm\[0-9\]+\[^\n\]*%zmm\[0-9\]+\[^\n\]*%zmm\[0-9\]+\{%k\[1-7\]\}(?:\n|\[ \\t\]+#)" 1  } } */
/* { dg-final { scan-assembler-times "vpinterleavelb\[ \\t\]+\[^\{\n\]*%zmm\[0-9\]+\[^\n\]*%zmm\[0-9\]+\[^\n\]*%zmm\[0-9\]+\{%k\[1-7\]\}\{z\}(?:\n|\[ \\t\]+#)" 1  } } */
/* { dg-final { scan-assembler-times "vpunpckhwd\[ \\t\]+\[^\{\n\]*%xmm\[0-9\]+\[^\n\]*%xmm\[0-9\]+\[^\n\]*%xmm\[0-9\]+(?:\n|\[ \\t\]+#)"  1  } } */
/* { dg-final { scan-assembler-times "vpunpckhwd\[ \\t\]+\[^\{\n\]*%xmm\[0-9\]+\[^\n\]*%xmm\[0-9\]+\[^\n\]*%xmm\[0-9\]+\{%k\[1-7\]\}(?:\n|\[ \\t\]+#)" 1  } } */
/* { dg-final { scan-assembler-times "vpunpckhwd\[ \\t\]+\[^\{\n\]*%xmm\[0-9\]+\[^\n\]*%xmm\[0-9\]+\[^\n\]*%xmm\[0-9\]+\{%k\[1-7\]\}\{z\}(?:\n|\[ \\t\]+#)" 1  } } */
/* { dg-final { scan-assembler-times "vpinterleavehw\[ \\t\]+\[^\{\n\]*%ymm\[0-9\]+\[^\n\]*%ymm\[0-9\]+\[^\n\]*%ymm\[0-9\]+(?:\n|\[ \\t\]+#)"  1  } } */
/* { dg-final { scan-assembler-times "vpinterleavehw\[ \\t\]+\[^\{\n\]*%ymm\[0-9\]+\[^\n\]*%ymm\[0-9\]+\[^\n\]*%ymm\[0-9\]+\{%k\[1-7\]\}(?:\n|\[ \\t\]+#)" 1  } } */
/* { dg-final { scan-assembler-times "vpinterleavehw\[ \\t\]+\[^\{\n\]*%ymm\[0-9\]+\[^\n\]*%ymm\[0-9\]+\[^\n\]*%ymm\[0-9\]+\{%k\[1-7\]\}\{z\}(?:\n|\[ \\t\]+#)" 1  } } */
/* { dg-final { scan-assembler-times "vpinterleavehw\[ \\t\]+\[^\{\n\]*%zmm\[0-9\]+\[^\n\]*%zmm\[0-9\]+\[^\n\]*%zmm\[0-9\]+(?:\n|\[ \\t\]+#)"  1  } } */
/* { dg-final { scan-assembler-times "vpinterleavehw\[ \\t\]+\[^\{\n\]*%zmm\[0-9\]+\[^\n\]*%zmm\[0-9\]+\[^\n\]*%zmm\[0-9\]+\{%k\[1-7\]\}(?:\n|\[ \\t\]+#)" 1  } } */
/* { dg-final { scan-assembler-times "vpinterleavehw\[ \\t\]+\[^\{\n\]*%zmm\[0-9\]+\[^\n\]*%zmm\[0-9\]+\[^\n\]*%zmm\[0-9\]+\{%k\[1-7\]\}\{z\}(?:\n|\[ \\t\]+#)" 1  } } */
/* { dg-final { scan-assembler-times "vpunpcklwd\[ \\t\]+\[^\{\n\]*%xmm\[0-9\]+\[^\n\]*%xmm\[0-9\]+\[^\n\]*%xmm\[0-9\]+(?:\n|\[ \\t\]+#)"  1  } } */
/* { dg-final { scan-assembler-times "vpunpcklwd\[ \\t\]+\[^\{\n\]*%xmm\[0-9\]+\[^\n\]*%xmm\[0-9\]+\[^\n\]*%xmm\[0-9\]+\{%k\[1-7\]\}(?:\n|\[ \\t\]+#)" 1  } } */
/* { dg-final { scan-assembler-times "vpunpcklwd\[ \\t\]+\[^\{\n\]*%xmm\[0-9\]+\[^\n\]*%xmm\[0-9\]+\[^\n\]*%xmm\[0-9\]+\{%k\[1-7\]\}\{z\}(?:\n|\[ \\t\]+#)" 1  } } */
/* { dg-final { scan-assembler-times "vpinterleavelw\[ \\t\]+\[^\{\n\]*%ymm\[0-9\]+\[^\n\]*%ymm\[0-9\]+\[^\n\]*%ymm\[0-9\]+(?:\n|\[ \\t\]+#)"  1  } } */
/* { dg-final { scan-assembler-times "vpinterleavelw\[ \\t\]+\[^\{\n\]*%ymm\[0-9\]+\[^\n\]*%ymm\[0-9\]+\[^\n\]*%ymm\[0-9\]+\{%k\[1-7\]\}(?:\n|\[ \\t\]+#)" 1  } } */
/* { dg-final { scan-assembler-times "vpinterleavelw\[ \\t\]+\[^\{\n\]*%ymm\[0-9\]+\[^\n\]*%ymm\[0-9\]+\[^\n\]*%ymm\[0-9\]+\{%k\[1-7\]\}\{z\}(?:\n|\[ \\t\]+#)" 1  } } */
/* { dg-final { scan-assembler-times "vpinterleavelw\[ \\t\]+\[^\{\n\]*%zmm\[0-9\]+\[^\n\]*%zmm\[0-9\]+\[^\n\]*%zmm\[0-9\]+(?:\n|\[ \\t\]+#)"  1  } } */
/* { dg-final { scan-assembler-times "vpinterleavelw\[ \\t\]+\[^\{\n\]*%zmm\[0-9\]+\[^\n\]*%zmm\[0-9\]+\[^\n\]*%zmm\[0-9\]+\{%k\[1-7\]\}(?:\n|\[ \\t\]+#)" 1  } } */
/* { dg-final { scan-assembler-times "vpinterleavelw\[ \\t\]+\[^\{\n\]*%zmm\[0-9\]+\[^\n\]*%zmm\[0-9\]+\[^\n\]*%zmm\[0-9\]+\{%k\[1-7\]\}\{z\}(?:\n|\[ \\t\]+#)" 1  } } */

#include <immintrin.h>

volatile __m512i m512i, _m512i, ___m512i;
volatile __m256i m256i, _m256i, ___m256i;
volatile __m128i m128i, _m128i, ___m128i;
volatile __mmask64 m64;
volatile __mmask32 m32;
volatile __mmask16 m16;
volatile __mmask16 m8;

void extern
avx10_3_test (void)
{
  m128i = _mm_interleavehi_epi8 (_m128i, m128i);
  m128i = _mm_mask_interleavehi_epi8 (_m128i, m16, m128i, ___m128i);
  m128i = _mm_maskz_interleavehi_epi8 (m16, m128i, _m128i);
  m256i = _mm256_interleavehi_epi8 (_m256i, m256i);
  m256i = _mm256_mask_interleavehi_epi8 (_m256i, m32, m256i, ___m256i);
  m256i = _mm256_maskz_interleavehi_epi8 (m32, m256i, _m256i);
  m512i = _mm512_interleavehi_epi8 (_m512i, m512i);
  m512i = _mm512_mask_interleavehi_epi8 (_m512i, m64, m512i, ___m512i);
  m512i = _mm512_maskz_interleavehi_epi8 (m64, m512i, _m512i);

  m128i = _mm_interleavelo_epi8 (_m128i, m128i);
  m128i = _mm_mask_interleavelo_epi8 (_m128i, m16, m128i, ___m128i);
  m128i = _mm_maskz_interleavelo_epi8 (m16, m128i, _m128i);
  m256i = _mm256_interleavelo_epi8 (_m256i, m256i);
  m256i = _mm256_mask_interleavelo_epi8 (_m256i, m32, m256i, ___m256i);
  m256i = _mm256_maskz_interleavelo_epi8 (m32, m256i, _m256i);
  m512i = _mm512_interleavelo_epi8 (_m512i, m512i);
  m512i = _mm512_mask_interleavelo_epi8 (_m512i, m64, m512i, ___m512i);
  m512i = _mm512_maskz_interleavelo_epi8 (m64, m512i, _m512i);

  m128i = _mm_interleavehi_epi16 (_m128i, m128i);
  m128i = _mm_mask_interleavehi_epi16 (_m128i, m8, m128i, ___m128i);
  m128i = _mm_maskz_interleavehi_epi16 (m8, m128i, _m128i);
  m256i = _mm256_interleavehi_epi16 (_m256i, m256i);
  m256i = _mm256_mask_interleavehi_epi16 (_m256i, m16, m256i, ___m256i);
  m256i = _mm256_maskz_interleavehi_epi16 (m16, m256i, _m256i);
  m512i = _mm512_interleavehi_epi16 (_m512i, m512i);
  m512i = _mm512_mask_interleavehi_epi16 (_m512i, m32, m512i, ___m512i);
  m512i = _mm512_maskz_interleavehi_epi16 (m32, m512i, _m512i);

  m128i = _mm_interleavelo_epi16 (_m128i, m128i);
  m128i = _mm_mask_interleavelo_epi16 (_m128i, m8, m128i, ___m128i);
  m128i = _mm_maskz_interleavelo_epi16 (m8, m128i, _m128i);
  m256i = _mm256_interleavelo_epi16 (_m256i, m256i);
  m256i = _mm256_mask_interleavelo_epi16 (_m256i, m16, m256i, ___m256i);
  m256i = _mm256_maskz_interleavelo_epi16 (m16, m256i, _m256i);
  m512i = _mm512_interleavelo_epi16 (_m512i, m512i);
  m512i = _mm512_mask_interleavelo_epi16 (_m512i, m32, m512i, ___m512i);
  m512i = _mm512_maskz_interleavelo_epi16 (m32, m512i, _m512i);
}
