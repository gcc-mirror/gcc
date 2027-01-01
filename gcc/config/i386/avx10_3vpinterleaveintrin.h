/* Copyright (C) 2026-2027 Free Software Foundation, Inc.

   This file is part of GCC.

   GCC is free software; you can redistribute it and/or modify
   it under the terms of the GNU General Public License as published by
   the Free Software Foundation; either version 3, or (at your option)
   any later version.

   GCC is distributed in the hope that it will be useful,
   but WITHOUT ANY WARRANTY; without even the implied warranty of
   MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
   GNU General Public License for more details.

   Under Section 7 of GPL version 3, you are granted additional
   permissions described in the GCC Runtime Library Exception, version
   3.1, as published by the Free Software Foundation.

   You should have received a copy of the GNU General Public License and
   a copy of the GCC Runtime Library Exception along with this program;
   see the files COPYING3 and COPYING.RUNTIME respectively.  If not, see
   <http://www.gnu.org/licenses/>.  */

#if !defined _IMMINTRIN_H_INCLUDED
#error "Never use <avx10_3vpinterleaveintrin.h> directly; include <immintrin.h> instead."
#endif

#ifndef _AVX10_3VPINTERLEAVEINTRIN_H_INCLUDED
#define _AVX10_3VPINTERLEAVEINTRIN_H_INCLUDED

#if !defined(__AVX10_3__)
#pragma GCC push_options
#pragma GCC target("avx10.3")
#define __DISABLE_AVX10_3__
#endif /* __AVX10_3__ */

extern __inline __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_interleavehi_epi8 (__m128i __A, __m128i __B)
{
  return (__m128i) __builtin_ia32_punpckhbw128_mask ((__v16qi) __A,
						     (__v16qi) __B,
						     (__v16qi)
						     _mm_undefined_si128 (),
						     (__mmask16) -1);
}

extern __inline __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_mask_interleavehi_epi8 (__m128i __W, __mmask16 __U, __m128i __A,
			    __m128i __B)
{
  return (__m128i) __builtin_ia32_punpckhbw128_mask ((__v16qi) __A,
						     (__v16qi) __B,
						     (__v16qi) __W,
						     (__mmask16) __U);
}

extern __inline __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_maskz_interleavehi_epi8 (__mmask16 __U, __m128i __A, __m128i __B)
{
  return (__m128i) __builtin_ia32_punpckhbw128_mask ((__v16qi) __A,
						     (__v16qi) __B,
						     (__v16qi)
						     _mm_setzero_si128 (),
						     (__mmask16) __U);
}

extern __inline __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_interleavehi_epi8 (__m256i __A, __m256i __B)
{
  return (__m256i) __builtin_ia32_vpinterleavehb256_mask ((__v32qi) __A,
							  (__v32qi) __B,
							  (__v32qi)
							  _mm256_undefined_si256 (),
							  (__mmask32) -1);
}

extern __inline __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_mask_interleavehi_epi8 (__m256i __W, __mmask32 __U, __m256i __A,
			       __m256i __B)
{
  return (__m256i) __builtin_ia32_vpinterleavehb256_mask ((__v32qi) __A,
							  (__v32qi) __B,
							  (__v32qi) __W,
							  (__mmask32) __U);
}

extern __inline __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_maskz_interleavehi_epi8 (__mmask32 __U, __m256i __A, __m256i __B)
{
  return (__m256i) __builtin_ia32_vpinterleavehb256_mask ((__v32qi) __A,
							  (__v32qi) __B,
							  (__v32qi)
							  _mm256_setzero_si256 (),
							  (__mmask32) __U);
}

extern __inline __m512i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_interleavehi_epi8 (__m512i __A, __m512i __B)
{
  return (__m512i) __builtin_ia32_vpinterleavehb512_mask ((__v64qi) __A,
							  (__v64qi) __B,
							  (__v64qi)
							  _mm512_undefined_si512 (),
							  (__mmask64) -1);
}

extern __inline __m512i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_mask_interleavehi_epi8 (__m512i __W, __mmask64 __U, __m512i __A,
			       __m512i __B)
{
  return (__m512i) __builtin_ia32_vpinterleavehb512_mask ((__v64qi) __A,
							  (__v64qi) __B,
							  (__v64qi) __W,
							  (__mmask64) __U);
}

extern __inline __m512i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_maskz_interleavehi_epi8 (__mmask64 __U, __m512i __A, __m512i __B)
{
  return (__m512i) __builtin_ia32_vpinterleavehb512_mask ((__v64qi) __A,
							  (__v64qi) __B,
							  (__v64qi)
							  _mm512_setzero_si512 (),
							  (__mmask64) __U);
}

extern __inline __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_interleavelo_epi8 (__m128i __A, __m128i __B)
{
  return (__m128i) __builtin_ia32_punpcklbw128_mask ((__v16qi) __A,
						     (__v16qi) __B,
						     (__v16qi)
						     _mm_undefined_si128 (),
						     (__mmask16) -1);
}

extern __inline __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_mask_interleavelo_epi8 (__m128i __W, __mmask16 __U, __m128i __A,
			    __m128i __B)
{
  return (__m128i) __builtin_ia32_punpcklbw128_mask ((__v16qi) __A,
						     (__v16qi) __B,
						     (__v16qi) __W,
						     (__mmask16) __U);
}

extern __inline __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_maskz_interleavelo_epi8 (__mmask16 __U, __m128i __A, __m128i __B)
{
  return (__m128i) __builtin_ia32_punpcklbw128_mask ((__v16qi) __A,
						     (__v16qi) __B,
						     (__v16qi)
						     _mm_setzero_si128 (),
						     (__mmask16) __U);
}

extern __inline __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_interleavelo_epi8 (__m256i __A, __m256i __B)
{
  return (__m256i) __builtin_ia32_vpinterleavelb256_mask ((__v32qi) __A,
							  (__v32qi) __B,
							  (__v32qi)
							  _mm256_undefined_si256 (),
							  (__mmask32) -1);
}

extern __inline __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_mask_interleavelo_epi8 (__m256i __W, __mmask32 __U, __m256i __A,
			       __m256i __B)
{
  return (__m256i) __builtin_ia32_vpinterleavelb256_mask ((__v32qi) __A,
							  (__v32qi) __B,
							  (__v32qi) __W,
							  (__mmask32) __U);
}

extern __inline __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_maskz_interleavelo_epi8 (__mmask32 __U, __m256i __A, __m256i __B)
{
  return (__m256i) __builtin_ia32_vpinterleavelb256_mask ((__v32qi) __A,
							  (__v32qi) __B,
							  (__v32qi)
							  _mm256_setzero_si256 (),
							  (__mmask32) __U);
}

extern __inline __m512i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_interleavelo_epi8 (__m512i __A, __m512i __B)
{
  return (__m512i) __builtin_ia32_vpinterleavelb512_mask ((__v64qi) __A,
							  (__v64qi) __B,
							  (__v64qi)
							  _mm512_undefined_si512 (),
							  (__mmask64) -1);
}

extern __inline __m512i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_mask_interleavelo_epi8 (__m512i __W, __mmask64 __U, __m512i __A,
			       __m512i __B)
{
  return (__m512i) __builtin_ia32_vpinterleavelb512_mask ((__v64qi) __A,
							  (__v64qi) __B,
							  (__v64qi) __W,
							  (__mmask64) __U);
}

extern __inline __m512i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_maskz_interleavelo_epi8 (__mmask64 __U, __m512i __A, __m512i __B)
{
  return (__m512i) __builtin_ia32_vpinterleavelb512_mask ((__v64qi) __A,
							  (__v64qi) __B,
							  (__v64qi)
							  _mm512_setzero_si512 (),
							  (__mmask64) __U);
}

extern __inline __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_interleavehi_epi16 (__m128i __A, __m128i __B)
{
  return (__m128i) __builtin_ia32_punpckhwd128_mask ((__v8hi) __A,
						     (__v8hi) __B,
						     (__v8hi)
						     _mm_undefined_si128 (),
						     (__mmask8) -1);
}

extern __inline __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_mask_interleavehi_epi16 (__m128i __W, __mmask8 __U, __m128i __A,
			     __m128i __B)
{
  return (__m128i) __builtin_ia32_punpckhwd128_mask ((__v8hi) __A,
						     (__v8hi) __B,
						     (__v8hi) __W,
						     (__mmask8) __U);
}

extern __inline __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_maskz_interleavehi_epi16 (__mmask8 __U, __m128i __A, __m128i __B)
{
  return (__m128i) __builtin_ia32_punpckhwd128_mask ((__v8hi) __A,
						     (__v8hi) __B,
						     (__v8hi)
						     _mm_setzero_si128 (),
						     (__mmask8) __U);
}

extern __inline __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_interleavehi_epi16 (__m256i __A, __m256i __B)
{
  return (__m256i) __builtin_ia32_vpinterleavehw256_mask ((__v16hi) __A,
							  (__v16hi) __B,
							  (__v16hi)
							  _mm256_undefined_si256 (),
							  (__mmask16) -1);
}

extern __inline __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_mask_interleavehi_epi16 (__m256i __W, __mmask16 __U, __m256i __A,
				__m256i __B)
{
  return (__m256i) __builtin_ia32_vpinterleavehw256_mask ((__v16hi) __A,
							  (__v16hi) __B,
							  (__v16hi) __W,
							  (__mmask16) __U);
}

extern __inline __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_maskz_interleavehi_epi16 (__mmask16 __U, __m256i __A, __m256i __B)
{
  return (__m256i) __builtin_ia32_vpinterleavehw256_mask ((__v16hi) __A,
							  (__v16hi) __B,
							  (__v16hi)
							  _mm256_setzero_si256 (),
							  (__mmask16) __U);
}

extern __inline __m512i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_interleavehi_epi16 (__m512i __A, __m512i __B)
{
  return (__m512i) __builtin_ia32_vpinterleavehw512_mask ((__v32hi) __A,
							  (__v32hi) __B,
							  (__v32hi)
							  _mm512_undefined_si512 (),
							  (__mmask32) -1);
}

extern __inline __m512i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_mask_interleavehi_epi16 (__m512i __W, __mmask32 __U, __m512i __A,
				__m512i __B)
{
  return (__m512i) __builtin_ia32_vpinterleavehw512_mask ((__v32hi) __A,
							  (__v32hi) __B,
							  (__v32hi) __W,
							  (__mmask32) __U);
}

extern __inline __m512i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_maskz_interleavehi_epi16 (__mmask32 __U, __m512i __A, __m512i __B)
{
  return (__m512i) __builtin_ia32_vpinterleavehw512_mask ((__v32hi) __A,
							  (__v32hi) __B,
							  (__v32hi)
							  _mm512_setzero_si512 (),
							  (__mmask32) __U);
}

extern __inline __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_interleavelo_epi16 (__m128i __A, __m128i __B)
{
  return (__m128i) __builtin_ia32_punpcklwd128_mask ((__v8hi) __A,
						     (__v8hi) __B,
						     (__v8hi)
						     _mm_undefined_si128 (),
						     (__mmask8) -1);
}

extern __inline __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_mask_interleavelo_epi16 (__m128i __W, __mmask8 __U, __m128i __A,
			     __m128i __B)
{
  return (__m128i) __builtin_ia32_punpcklwd128_mask ((__v8hi) __A,
						     (__v8hi) __B,
						     (__v8hi) __W,
						     (__mmask8) __U);
}

extern __inline __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_maskz_interleavelo_epi16 (__mmask8 __U, __m128i __A, __m128i __B)
{
  return (__m128i) __builtin_ia32_punpcklwd128_mask ((__v8hi) __A,
						     (__v8hi) __B,
						     (__v8hi)
						     _mm_setzero_si128 (),
						     (__mmask8) __U);
}

extern __inline __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_interleavelo_epi16 (__m256i __A, __m256i __B)
{
  return (__m256i) __builtin_ia32_vpinterleavelw256_mask ((__v16hi) __A,
							  (__v16hi) __B,
							  (__v16hi)
							  _mm256_undefined_si256 (),
							  (__mmask16) -1);
}

extern __inline __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_mask_interleavelo_epi16 (__m256i __W, __mmask16 __U, __m256i __A,
				__m256i __B)
{
  return (__m256i) __builtin_ia32_vpinterleavelw256_mask ((__v16hi) __A,
							  (__v16hi) __B,
							  (__v16hi) __W,
							  (__mmask16) __U);
}

extern __inline __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_maskz_interleavelo_epi16 (__mmask16 __U, __m256i __A, __m256i __B)
{
  return (__m256i) __builtin_ia32_vpinterleavelw256_mask ((__v16hi) __A,
							  (__v16hi) __B,
							  (__v16hi)
							  _mm256_setzero_si256 (),
							  (__mmask16) __U);
}

extern __inline __m512i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_interleavelo_epi16 (__m512i __A, __m512i __B)
{
  return (__m512i) __builtin_ia32_vpinterleavelw512_mask ((__v32hi) __A,
							  (__v32hi) __B,
							  (__v32hi)
							  _mm512_undefined_si512 (),
							  (__mmask32) -1);
}

extern __inline __m512i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_mask_interleavelo_epi16 (__m512i __W, __mmask32 __U, __m512i __A,
				__m512i __B)
{
  return (__m512i) __builtin_ia32_vpinterleavelw512_mask ((__v32hi) __A,
							  (__v32hi) __B,
							  (__v32hi) __W,
							  (__mmask32) __U);
}

extern __inline __m512i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_maskz_interleavelo_epi16 (__mmask32 __U, __m512i __A, __m512i __B)
{
  return (__m512i) __builtin_ia32_vpinterleavelw512_mask ((__v32hi) __A,
							  (__v32hi) __B,
							  (__v32hi)
							  _mm512_setzero_si512 (),
							  (__mmask32) __U);
}

#ifdef __DISABLE_AVX10_3__
#undef __DISABLE_AVX10_3__
#pragma GCC pop_options
#endif /* __DISABLE_AVX10_3__ */

#endif /* __AVX10_3VPINTERLEAVEINTRIN_H_INCLUDED */
