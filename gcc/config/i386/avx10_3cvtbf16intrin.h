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
#error "Never use <avx10_3cvtbf16intrin.h> directly; include <immintrin.h> instead."
#endif

#ifndef _AVX10_3CVTBF16INTRIN_H_INCLUDED
#define _AVX10_3CVTBF16INTRIN_H_INCLUDED

#if !defined(__AVX10_3__)
#pragma GCC push_options
#pragma GCC target("avx10.3")
#define __DISABLE_AVX10_3__
#endif /* __AVX10_3__ */

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_cvtbiasbf16_bf8 (__m128i __A, __m128bh __B)
{
  return (__m128i) __builtin_ia32_vcvtbiasbf162bf8128_mask ((__v16qi) __A,
							    (__v8bf) __B,
							    (__v16qi)(__m128i)
							    _mm_undefined_si128 (),
							    (__mmask8) -1);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_mask_cvtbiasbf16_bf8 (__m128i __W, __mmask8 __U, __m128i __A,
			  __m128bh __B)
{
  return (__m128i) __builtin_ia32_vcvtbiasbf162bf8128_mask ((__v16qi) __A,
							    (__v8bf) __B,
							    (__v16qi)(__m128i) __W,
							    (__mmask8) __U);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_maskz_cvtbiasbf16_bf8 (__mmask8 __U, __m128i __A, __m128bh __B)
{
  return (__m128i) __builtin_ia32_vcvtbiasbf162bf8128_mask ((__v16qi) __A,
							    (__v8bf) __B,
							    (__v16qi)(__m128i)
							    _mm_setzero_si128 (),
							    (__mmask8) __U);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_cvtbiasbf16_bf8 (__m256i __A, __m256bh __B)
{
  return (__m128i) __builtin_ia32_vcvtbiasbf162bf8256_mask ((__v32qi) __A,
							    (__v16bf) __B,
							    (__v16qi)(__m128i)
							    _mm_undefined_si128 (),
							    (__mmask16) -1);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_mask_cvtbiasbf16_bf8 (__m128i __W, __mmask16 __U, __m256i __A,
			     __m256bh __B)
{
  return (__m128i) __builtin_ia32_vcvtbiasbf162bf8256_mask ((__v32qi) __A,
							    (__v16bf) __B,
							    (__v16qi)(__m128i) __W,
							    (__mmask16) __U);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_maskz_cvtbiasbf16_bf8 (__mmask16 __U, __m256i __A, __m256bh __B)
{
  return (__m128i) __builtin_ia32_vcvtbiasbf162bf8256_mask ((__v32qi) __A,
							    (__v16bf) __B,
							    (__v16qi)(__m128i)
							    _mm_setzero_si128 (),
							    (__mmask16) __U);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_cvtbiasbf16_bf8 (__m512i __A, __m512bh __B)
{
  return (__m256i) __builtin_ia32_vcvtbiasbf162bf8512_mask ((__v64qi) __A,
							    (__v32bf) __B,
							    (__v32qi)(__m256i)
							    _mm256_undefined_si256 (),
							    (__mmask32) -1);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_mask_cvtbiasbf16_bf8 (__m256i __W, __mmask32 __U,
			   __m512i __A, __m512bh __B)
{
  return (__m256i) __builtin_ia32_vcvtbiasbf162bf8512_mask ((__v64qi) __A,
							    (__v32bf) __B,
							    (__v32qi)(__m256i) __W,
							    (__mmask32) __U);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_maskz_cvtbiasbf16_bf8 (__mmask32 __U, __m512i __A, __m512bh __B)
{
  return (__m256i) __builtin_ia32_vcvtbiasbf162bf8512_mask ((__v64qi) __A,
							    (__v32bf) __B,
							    (__v32qi)(__m256i)
							    _mm256_setzero_si256 (),
							    (__mmask32) __U);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_cvts_biasbf16_bf8 (__m128i __A, __m128bh __B)
{
  return (__m128i) __builtin_ia32_vcvtbiasbf162bf8s128_mask ((__v16qi) __A,
							     (__v8bf) __B,
							     (__v16qi)(__m128i)
							     _mm_undefined_si128 (),
							     (__mmask8) -1);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_mask_cvts_biasbf16_bf8 (__m128i __W, __mmask8 __U,
			    __m128i __A, __m128bh __B)
{
  return (__m128i) __builtin_ia32_vcvtbiasbf162bf8s128_mask ((__v16qi) __A,
							     (__v8bf) __B,
							     (__v16qi)(__m128i) __W,
							     (__mmask8) __U);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_maskz_cvts_biasbf16_bf8 (__mmask8 __U, __m128i __A, __m128bh __B)
{
  return (__m128i) __builtin_ia32_vcvtbiasbf162bf8s128_mask ((__v16qi) __A,
							     (__v8bf) __B,
							     (__v16qi)(__m128i)
							     _mm_setzero_si128 (),
							     (__mmask8) __U);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_cvts_biasbf16_bf8 (__m256i __A, __m256bh __B)
{
  return (__m128i) __builtin_ia32_vcvtbiasbf162bf8s256_mask ((__v32qi) __A,
							     (__v16bf) __B,
							     (__v16qi)(__m128i)
							     _mm_undefined_si128 (),
							     (__mmask16) -1);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_mask_cvts_biasbf16_bf8 (__m128i __W, __mmask16 __U,
			       __m256i __A, __m256bh __B)
{
  return (__m128i) __builtin_ia32_vcvtbiasbf162bf8s256_mask ((__v32qi) __A,
							     (__v16bf) __B,
							     (__v16qi)(__m128i) __W,
							     (__mmask16) __U);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_maskz_cvts_biasbf16_bf8 (__mmask16 __U, __m256i __A, __m256bh __B)
{
  return (__m128i) __builtin_ia32_vcvtbiasbf162bf8s256_mask ((__v32qi) __A,
							     (__v16bf) __B,
							     (__v16qi)(__m128i)
							     _mm_setzero_si128 (),
							     (__mmask16) __U);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_cvts_biasbf16_bf8 (__m512i __A, __m512bh __B)
{
  return (__m256i) __builtin_ia32_vcvtbiasbf162bf8s512_mask ((__v64qi) __A,
							     (__v32bf) __B,
							     (__v32qi)(__m256i)
							     _mm256_undefined_si256 (),
							     (__mmask32) -1);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_mask_cvts_biasbf16_bf8 (__m256i __W, __mmask32 __U,
			       __m512i __A, __m512bh __B)
{
  return (__m256i) __builtin_ia32_vcvtbiasbf162bf8s512_mask ((__v64qi) __A,
							     (__v32bf) __B,
							     (__v32qi)(__m256i) __W,
							     (__mmask32) __U);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_maskz_cvts_biasbf16_bf8 (__mmask32 __U, __m512i __A, __m512bh __B)
{
  return (__m256i) __builtin_ia32_vcvtbiasbf162bf8s512_mask ((__v64qi) __A,
							     (__v32bf) __B,
							     (__v32qi)(__m256i)
							     _mm256_setzero_si256 (),
							     (__mmask32) __U);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_cvtbiasbf16_hf8 (__m128i __A, __m128bh __B)
{
  return (__m128i) __builtin_ia32_vcvtbiasbf162hf8128_mask ((__v16qi) __A,
							    (__v8bf) __B,
							    (__v16qi)(__m128i)
							    _mm_undefined_si128 (),
							    (__mmask8) -1);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_mask_cvtbiasbf16_hf8 (__m128i __W, __mmask8 __U, __m128i __A,
			  __m128bh __B)
{
  return (__m128i) __builtin_ia32_vcvtbiasbf162hf8128_mask ((__v16qi) __A,
							    (__v8bf) __B,
							    (__v16qi)(__m128i) __W,
							    (__mmask8) __U);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_maskz_cvtbiasbf16_hf8 (__mmask8 __U, __m128i __A, __m128bh __B)
{
  return (__m128i) __builtin_ia32_vcvtbiasbf162hf8128_mask ((__v16qi) __A,
							    (__v8bf) __B,
							    (__v16qi)(__m128i)
							    _mm_setzero_si128 (),
							    (__mmask8) __U);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_cvtbiasbf16_hf8 (__m256i __A, __m256bh __B)
{
  return (__m128i) __builtin_ia32_vcvtbiasbf162hf8256_mask ((__v32qi) __A,
							    (__v16bf) __B,
							    (__v16qi)(__m128i)
							    _mm_undefined_si128 (),
							    (__mmask16) -1);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_mask_cvtbiasbf16_hf8 (__m128i __W, __mmask16 __U,
			     __m256i __A, __m256bh __B)
{
  return (__m128i) __builtin_ia32_vcvtbiasbf162hf8256_mask ((__v32qi) __A,
							    (__v16bf) __B,
							    (__v16qi)(__m128i) __W,
							    (__mmask16) __U);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_maskz_cvtbiasbf16_hf8 (__mmask16 __U, __m256i __A, __m256bh __B)
{
  return (__m128i) __builtin_ia32_vcvtbiasbf162hf8256_mask ((__v32qi) __A,
							    (__v16bf) __B,
							    (__v16qi)(__m128i)
							    _mm_setzero_si128 (),
							    (__mmask16) __U);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_cvtbiasbf16_hf8 (__m512i __A, __m512bh __B)
{
  return (__m256i) __builtin_ia32_vcvtbiasbf162hf8512_mask ((__v64qi) __A,
							    (__v32bf) __B,
							    (__v32qi)(__m256i)
							    _mm256_undefined_si256 (),
							    (__mmask32) -1);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_mask_cvtbiasbf16_hf8 (__m256i __W, __mmask32 __U, __m512i __A,
			     __m512bh __B)
{
  return (__m256i) __builtin_ia32_vcvtbiasbf162hf8512_mask ((__v64qi) __A,
							    (__v32bf) __B,
							    (__v32qi)(__m256i) __W,
							    (__mmask32) __U);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_maskz_cvtbiasbf16_hf8 (__mmask32 __U, __m512i __A, __m512bh __B)
{
  return (__m256i) __builtin_ia32_vcvtbiasbf162hf8512_mask ((__v64qi) __A,
							    (__v32bf) __B,
							    (__v32qi)(__m256i)
							    _mm256_setzero_si256 (),
							    (__mmask32) __U);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_cvts_biasbf16_hf8 (__m128i __A, __m128bh __B)
{
  return (__m128i) __builtin_ia32_vcvtbiasbf162hf8s128_mask ((__v16qi) __A,
							     (__v8bf) __B,
							     (__v16qi)(__m128i)
							     _mm_undefined_si128 (),
							     (__mmask8) -1);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_mask_cvts_biasbf16_hf8 (__m128i __W, __mmask8 __U,
			    __m128i __A, __m128bh __B)
{
  return (__m128i) __builtin_ia32_vcvtbiasbf162hf8s128_mask ((__v16qi) __A,
							     (__v8bf) __B,
							     (__v16qi)(__m128i) __W,
							     (__mmask8) __U);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_maskz_cvts_biasbf16_hf8 (__mmask8 __U, __m128i __A, __m128bh __B)
{
  return (__m128i) __builtin_ia32_vcvtbiasbf162hf8s128_mask ((__v16qi) __A,
							     (__v8bf) __B,
							     (__v16qi)(__m128i)
							     _mm_setzero_si128 (),
							     (__mmask8) __U);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_cvts_biasbf16_hf8 (__m256i __A, __m256bh __B)
{
  return (__m128i) __builtin_ia32_vcvtbiasbf162hf8s256_mask ((__v32qi) __A,
							     (__v16bf) __B,
							     (__v16qi)(__m128i)
							     _mm_undefined_si128 (),
							     (__mmask16) -1);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_mask_cvts_biasbf16_hf8 (__m128i __W, __mmask16 __U,
			       __m256i __A, __m256bh __B)
{
  return (__m128i) __builtin_ia32_vcvtbiasbf162hf8s256_mask ((__v32qi) __A,
							     (__v16bf) __B,
							     (__v16qi)(__m128i) __W,
							     (__mmask16) __U);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_maskz_cvts_biasbf16_hf8 (__mmask16 __U, __m256i __A, __m256bh __B)
{
  return (__m128i) __builtin_ia32_vcvtbiasbf162hf8s256_mask ((__v32qi) __A,
							     (__v16bf) __B,
							     (__v16qi)(__m128i)
							     _mm_setzero_si128 (),
							     (__mmask16) __U);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_cvts_biasbf16_hf8 (__m512i __A, __m512bh __B)
{
  return (__m256i) __builtin_ia32_vcvtbiasbf162hf8s512_mask ((__v64qi) __A,
							     (__v32bf) __B,
							     (__v32qi)(__m256i)
							     _mm256_undefined_si256 (),
							     (__mmask32) -1);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_mask_cvts_biasbf16_hf8 (__m256i __W, __mmask32 __U,
			       __m512i __A, __m512bh __B)
{
  return (__m256i) __builtin_ia32_vcvtbiasbf162hf8s512_mask ((__v64qi) __A,
							     (__v32bf) __B,
							     (__v32qi)(__m256i) __W,
							     (__mmask32) __U);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_maskz_cvts_biasbf16_hf8 (__mmask32 __U, __m512i __A, __m512bh __B)
{
  return (__m256i) __builtin_ia32_vcvtbiasbf162hf8s512_mask ((__v64qi) __A,
							     (__v32bf) __B,
							     (__v32qi)(__m256i)
							     _mm256_setzero_si256 (),
							     (__mmask32) __U);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_cvt2bf16_bf8 (__m128bh __A, __m128bh __B)
{
  return (__m128i) __builtin_ia32_vcvt2bf162bf8128_mask ((__v8bf) __A,
							 (__v8bf) __B,
							 (__v16qi)(__m128i)
							 _mm_undefined_si128 (),
							 (__mmask16) -1);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_mask_cvt2bf16_bf8 (__m128i __W, __mmask16 __U,
		       __m128bh __A, __m128bh __B)
{
  return (__m128i) __builtin_ia32_vcvt2bf162bf8128_mask ((__v8bf) __A,
							 (__v8bf) __B,
							 (__v16qi) __W,
							 (__mmask16) __U);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_maskz_cvt2bf16_bf8 (__mmask16 __U, __m128bh __A, __m128bh __B)
{
  return (__m128i) __builtin_ia32_vcvt2bf162bf8128_mask ((__v8bf) __A,
							 (__v8bf) __B,
							 (__v16qi)(__m128i)
							 _mm_setzero_si128 (),
							 (__mmask16) __U);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_cvt2bf16_bf8 (__m256bh __A, __m256bh __B)
{
  return (__m256i) __builtin_ia32_vcvt2bf162bf8256_mask ((__v16bf) __A,
							 (__v16bf) __B,
							 (__v32qi)(__m256i)
							 _mm256_undefined_si256 (),
							 (__mmask32) -1);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_mask_cvt2bf16_bf8 (__m256i __W, __mmask32 __U,
			  __m256bh __A, __m256bh __B)
{
  return (__m256i) __builtin_ia32_vcvt2bf162bf8256_mask ((__v16bf) __A,
							 (__v16bf) __B,
							 (__v32qi) __W,
							 (__mmask32) __U);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_maskz_cvt2bf16_bf8 (__mmask32 __U, __m256bh __A, __m256bh __B)
{
  return (__m256i) __builtin_ia32_vcvt2bf162bf8256_mask ((__v16bf) __A,
							 (__v16bf) __B,
							 (__v32qi)(__m256i)
							 _mm256_setzero_si256 (),
							 (__mmask32) __U);
}

extern __inline__ __m512i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_cvt2bf16_bf8 (__m512bh __A, __m512bh __B)
{
  return (__m512i) __builtin_ia32_vcvt2bf162bf8512_mask ((__v32bf) __A,
							 (__v32bf) __B,
							 (__v64qi)(__m512i)
							 _mm512_undefined_si512 (),
							 (__mmask64) -1);
}

extern __inline__ __m512i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_mask_cvt2bf16_bf8 (__m512i __W, __mmask64 __U,
			  __m512bh __A, __m512bh __B)
{
  return (__m512i) __builtin_ia32_vcvt2bf162bf8512_mask ((__v32bf) __A,
							 (__v32bf) __B,
							 (__v64qi) __W,
							 (__mmask64) __U);
}

extern __inline__ __m512i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_maskz_cvt2bf16_bf8 (__mmask64 __U,  __m512bh __A, __m512bh __B)
{
  return (__m512i) __builtin_ia32_vcvt2bf162bf8512_mask ((__v32bf) __A,
							 (__v32bf) __B,
							 (__v64qi)(__m512i)
							 _mm512_setzero_si512 (),
							 (__mmask64) __U);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_cvts_2bf16_bf8 (__m128bh __A, __m128bh __B)
{
  return (__m128i) __builtin_ia32_vcvt2bf162bf8s128_mask ((__v8bf) __A,
							  (__v8bf) __B,
							  (__v16qi)(__m128i)
							  _mm_undefined_si128 (),
							  (__mmask16) -1);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_mask_cvts_2bf16_bf8 (__m128i __W, __mmask16 __U,
			 __m128bh __A, __m128bh __B)
{
  return (__m128i) __builtin_ia32_vcvt2bf162bf8s128_mask ((__v8bf) __A,
							  (__v8bf) __B,
							  (__v16qi) __W,
							  (__mmask16) __U);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_maskz_cvts_2bf16_bf8 (__mmask16 __U, __m128bh __A, __m128bh __B)
{
  return (__m128i) __builtin_ia32_vcvt2bf162bf8s128_mask ((__v8bf) __A,
							  (__v8bf) __B,
							  (__v16qi)(__m128i)
							  _mm_setzero_si128 (),
							  (__mmask16) __U);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_cvts_2bf16_bf8 (__m256bh __A, __m256bh __B)
{
  return (__m256i) __builtin_ia32_vcvt2bf162bf8s256_mask ((__v16bf) __A,
							  (__v16bf) __B,
							  (__v32qi)(__m256i)
							  _mm256_undefined_si256 (),
							  (__mmask32) -1);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_mask_cvts_2bf16_bf8 (__m256i __W, __mmask32 __U,
			    __m256bh __A, __m256bh __B)
{
  return (__m256i) __builtin_ia32_vcvt2bf162bf8s256_mask ((__v16bf) __A,
							  (__v16bf) __B,
							  (__v32qi) __W,
							  (__mmask32) __U);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_maskz_cvts_2bf16_bf8 (__mmask32 __U, __m256bh __A, __m256bh __B)
{
  return (__m256i) __builtin_ia32_vcvt2bf162bf8s256_mask ((__v16bf) __A,
							  (__v16bf) __B,
							  (__v32qi)(__m256i)
							  _mm256_setzero_si256 (),
							  (__mmask32) __U);
}

extern __inline__ __m512i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_cvts_2bf16_bf8 (__m512bh __A, __m512bh __B)
{
  return (__m512i) __builtin_ia32_vcvt2bf162bf8s512_mask ((__v32bf) __A,
							  (__v32bf) __B,
							  (__v64qi)(__m512i)
							  _mm512_undefined_si512 (),
							  (__mmask64) -1);
}

extern __inline__ __m512i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_mask_cvts_2bf16_bf8 (__m512i __W, __mmask64 __U,
			    __m512bh __A, __m512bh __B)
{
  return (__m512i) __builtin_ia32_vcvt2bf162bf8s512_mask ((__v32bf) __A,
							  (__v32bf) __B,
							  (__v64qi) __W,
							  (__mmask64) __U);
}

extern __inline__ __m512i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_maskz_cvts_2bf16_bf8 (__mmask64 __U, __m512bh __A, __m512bh __B)
{
  return (__m512i) __builtin_ia32_vcvt2bf162bf8s512_mask ((__v32bf) __A,
							  (__v32bf) __B,
							  (__v64qi)(__m512i)
							  _mm512_setzero_si512 (),
							  (__mmask64) __U);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_cvt2bf16_hf8 (__m128bh __A, __m128bh __B)
{
  return (__m128i) __builtin_ia32_vcvt2bf162hf8128_mask ((__v8bf) __A,
							 (__v8bf) __B,
							 (__v16qi)(__m128i)
							 _mm_undefined_si128 (),
							 (__mmask16) -1);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_mask_cvt2bf16_hf8 (__m128i __W, __mmask16 __U,
		       __m128bh __A, __m128bh __B)
{
  return (__m128i) __builtin_ia32_vcvt2bf162hf8128_mask ((__v8bf) __A,
							 (__v8bf) __B,
							 (__v16qi) __W,
							 (__mmask16) __U);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_maskz_cvt2bf16_hf8 (__mmask16 __U, __m128bh __A, __m128bh __B)
{
  return (__m128i) __builtin_ia32_vcvt2bf162hf8128_mask ((__v8bf) __A,
							 (__v8bf) __B,
							 (__v16qi)(__m128i)
							 _mm_setzero_si128 (),
							 (__mmask16) __U);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_cvt2bf16_hf8 (__m256bh __A, __m256bh __B)
{
  return (__m256i) __builtin_ia32_vcvt2bf162hf8256_mask ((__v16bf) __A,
							 (__v16bf) __B,
							 (__v32qi)(__m256i)
							 _mm256_undefined_si256 (),
							 (__mmask32) -1);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_mask_cvt2bf16_hf8 (__m256i __W, __mmask32 __U,
			  __m256bh __A, __m256bh __B)
{
  return (__m256i) __builtin_ia32_vcvt2bf162hf8256_mask ((__v16bf) __A,
							 (__v16bf) __B,
							 (__v32qi) __W,
							 (__mmask32) __U);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_maskz_cvt2bf16_hf8 (__mmask32 __U, __m256bh __A, __m256bh __B)
{
  return (__m256i) __builtin_ia32_vcvt2bf162hf8256_mask ((__v16bf) __A,
							 (__v16bf) __B,
							 (__v32qi)(__m256i)
							 _mm256_setzero_si256 (),
							 (__mmask32) __U);
}

extern __inline__ __m512i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_cvt2bf16_hf8 (__m512bh __A, __m512bh __B)
{
  return (__m512i) __builtin_ia32_vcvt2bf162hf8512_mask ((__v32bf) __A,
							 (__v32bf) __B,
							 (__v64qi)(__m512i)
							 _mm512_undefined_si512 (),
							 (__mmask64) -1);
}

extern __inline__ __m512i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_mask_cvt2bf16_hf8 (__m512i __W, __mmask64 __U,
			  __m512bh __A, __m512bh __B)
{
  return (__m512i) __builtin_ia32_vcvt2bf162hf8512_mask ((__v32bf) __A,
							 (__v32bf) __B,
							 (__v64qi) __W,
							 (__mmask64) __U);
}

extern __inline__ __m512i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_maskz_cvt2bf16_hf8 (__mmask64 __U, __m512bh __A, __m512bh __B)
{
  return (__m512i) __builtin_ia32_vcvt2bf162hf8512_mask ((__v32bf) __A,
							 (__v32bf) __B,
							 (__v64qi)(__m512i)
							 _mm512_setzero_si512 (),
							 (__mmask64) __U);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_cvts_2bf16_hf8 (__m128bh __A, __m128bh __B)
{
  return (__m128i) __builtin_ia32_vcvt2bf162hf8s128_mask ((__v8bf) __A,
							  (__v8bf) __B,
							  (__v16qi)(__m128i)
							  _mm_undefined_si128 (),
							  (__mmask16) -1);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_mask_cvts_2bf16_hf8 (__m128i __W, __mmask16 __U,
			 __m128bh __A, __m128bh __B)
{
  return (__m128i) __builtin_ia32_vcvt2bf162hf8s128_mask ((__v8bf) __A,
							  (__v8bf) __B,
							  (__v16qi) __W,
							  (__mmask16) __U);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_maskz_cvts_2bf16_hf8 (__mmask16 __U, __m128bh __A, __m128bh __B)
{
  return (__m128i) __builtin_ia32_vcvt2bf162hf8s128_mask ((__v8bf) __A,
							  (__v8bf) __B,
							  (__v16qi)(__m128i)
							  _mm_setzero_si128 (),
							  (__mmask16) __U);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_cvts_2bf16_hf8 (__m256bh __A, __m256bh __B)
{
  return (__m256i) __builtin_ia32_vcvt2bf162hf8s256_mask ((__v16bf) __A,
							  (__v16bf) __B,
							  (__v32qi)(__m256i)
							  _mm256_undefined_si256 (),
							  (__mmask32) -1);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_mask_cvts_2bf16_hf8 (__m256i __W, __mmask32 __U,
			    __m256bh __A, __m256bh __B)
{
  return (__m256i) __builtin_ia32_vcvt2bf162hf8s256_mask ((__v16bf) __A,
							  (__v16bf) __B,
							  (__v32qi) __W,
							  (__mmask32) __U);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_maskz_cvts_2bf16_hf8 (__mmask32 __U, __m256bh __A, __m256bh __B)
{
  return (__m256i) __builtin_ia32_vcvt2bf162hf8s256_mask ((__v16bf) __A,
							  (__v16bf) __B,
							  (__v32qi)(__m256i)
							  _mm256_setzero_si256 (),
							  (__mmask32) __U);
}

extern __inline__ __m512i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_cvts_2bf16_hf8 (__m512bh __A, __m512bh __B)
{
  return (__m512i) __builtin_ia32_vcvt2bf162hf8s512_mask ((__v32bf) __A,
							  (__v32bf) __B,
							  (__v64qi)(__m512i)
							  _mm512_undefined_si512 (),
							  (__mmask64) -1);
}

extern __inline__ __m512i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_mask_cvts_2bf16_hf8 (__m512i __W, __mmask64 __U,
			    __m512bh __A, __m512bh __B)
{
  return (__m512i) __builtin_ia32_vcvt2bf162hf8s512_mask ((__v32bf) __A,
							  (__v32bf) __B,
							  (__v64qi) __W,
							  (__mmask64) __U);
}

extern __inline__ __m512i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_maskz_cvts_2bf16_hf8 (__mmask64 __U, __m512bh __A, __m512bh __B)
{
  return (__m512i) __builtin_ia32_vcvt2bf162hf8s512_mask ((__v32bf) __A,
							  (__v32bf) __B,
							  (__v64qi)(__m512i)
							  _mm512_setzero_si512 (),
							  (__mmask64) __U);
}

extern __inline__ __m128bh
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_cvthf8_pbh (__m128i __A)
{
  return (__m128bh) __builtin_ia32_vcvthf82bf16128_mask ((__v16qi) __A,
							 (__v8bf)(__m128bh)
							 _mm_undefined_pbh (),
							 (__mmask8) -1);
}

extern __inline__ __m128bh
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_mask_cvthf8_pbh (__m128bh __W, __mmask8 __U, __m128i __A)
{
  return (__m128bh) __builtin_ia32_vcvthf82bf16128_mask ((__v16qi) __A,
							 (__v8bf)(__m128bh) __W,
							 (__mmask8) __U);
}

extern __inline__ __m128bh
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_maskz_cvthf8_pbh (__mmask8 __U, __m128i __A)
{
  return (__m128bh) __builtin_ia32_vcvthf82bf16128_mask ((__v16qi) __A,
							 (__v8bf)(__m128bh)
							 _mm_setzero_pbh (),
							 (__mmask8) __U);
}

extern __inline__ __m256bh
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_cvthf8_pbh (__m128i __A)
{
  return (__m256bh) __builtin_ia32_vcvthf82bf16256_mask ((__v16qi) __A,
							 (__v16bf)(__m256bh)
							 _mm256_undefined_pbh (),
							 (__mmask16) -1);
}

extern __inline__ __m256bh
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_mask_cvthf8_pbh (__m256bh __W, __mmask16 __U, __m128i __A)
{
  return (__m256bh) __builtin_ia32_vcvthf82bf16256_mask ((__v16qi) __A,
							 (__v16bf)(__m256bh) __W,
							 (__mmask16) __U);
}

extern __inline__ __m256bh
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_maskz_cvthf8_pbh (__mmask16 __U, __m128i __A)
{
  return (__m256bh) __builtin_ia32_vcvthf82bf16256_mask ((__v16qi) __A,
							 (__v16bf)(__m256bh)
							 _mm256_setzero_pbh (),
							 (__mmask16) __U);
}

extern __inline__ __m512bh
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_cvthf8_pbh (__m256i __A)
{
  return (__m512bh) __builtin_ia32_vcvthf82bf16512_mask ((__v32qi) __A,
							 (__v32bf) (__m512bh)
							 _mm512_undefined_pbh (),
							 (__mmask32) -1);
}

extern __inline__ __m512bh
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_mask_cvthf8_pbh (__m512bh __W, __mmask32 __U, __m256i __A)
{
  return (__m512bh) __builtin_ia32_vcvthf82bf16512_mask ((__v32qi) __A,
							 (__v32bf) (__m512bh) __W,
							 (__mmask32) __U);
}

extern __inline__ __m512bh
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_maskz_cvthf8_pbh (__mmask32 __U, __m256i __A)
{
  return (__m512bh) __builtin_ia32_vcvthf82bf16512_mask ((__v32qi) __A,
							 (__v32bf) (__m512bh)
							 _mm512_setzero_pbh (),
							 (__mmask32) __U);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_cvt2bf16_uf8 (__m128bh __A, __m128bh __B)
{
  return (__m128i) __builtin_ia32_vcvt2bf162uf8128_mask ((__v8bf) __A,
							 (__v8bf) __B,
							 (__v16qi)(__m128i)
							 _mm_undefined_si128 (),
							 (__mmask16) -1);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_mask_cvt2bf16_uf8 (__m128i __W, __mmask16 __U,
		       __m128bh __A, __m128bh __B)
{
  return (__m128i) __builtin_ia32_vcvt2bf162uf8128_mask ((__v8bf) __A,
							 (__v8bf) __B,
							 (__v16qi) __W,
							 (__mmask16) __U);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_maskz_cvt2bf16_uf8 (__mmask16 __U, __m128bh __A, __m128bh __B)
{
  return (__m128i) __builtin_ia32_vcvt2bf162uf8128_mask ((__v8bf) __A,
							 (__v8bf) __B,
							 (__v16qi)(__m128i)
							 _mm_setzero_si128 (),
							 (__mmask16) __U);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_cvt2bf16_uf8 (__m256bh __A, __m256bh __B)
{
  return (__m256i) __builtin_ia32_vcvt2bf162uf8256_mask ((__v16bf) __A,
							 (__v16bf) __B,
							 (__v32qi)(__m256i)
							 _mm256_undefined_si256 (),
							 (__mmask32) -1);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_mask_cvt2bf16_uf8 (__m256i __W, __mmask32 __U,
			  __m256bh __A, __m256bh __B)
{
  return (__m256i) __builtin_ia32_vcvt2bf162uf8256_mask ((__v16bf) __A,
							 (__v16bf) __B,
							 (__v32qi) __W,
							 (__mmask32) __U);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_maskz_cvt2bf16_uf8 (__mmask32 __U, __m256bh __A, __m256bh __B)
{
  return (__m256i) __builtin_ia32_vcvt2bf162uf8256_mask ((__v16bf) __A,
							 (__v16bf) __B,
							 (__v32qi)(__m256i)
							 _mm256_setzero_si256 (),
							 (__mmask32) __U);
}

extern __inline__ __m512i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_cvt2bf16_uf8 (__m512bh __A, __m512bh __B)
{
  return (__m512i) __builtin_ia32_vcvt2bf162uf8512_mask ((__v32bf) __A,
							 (__v32bf) __B,
							 (__v64qi)(__m512i)
							 _mm512_undefined_si512 (),
							 (__mmask64) -1);
}

extern __inline__ __m512i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_mask_cvt2bf16_uf8 (__m512i __W, __mmask64 __U,
			  __m512bh __A, __m512bh __B)
{
  return (__m512i) __builtin_ia32_vcvt2bf162uf8512_mask ((__v32bf) __A,
							 (__v32bf) __B,
							 (__v64qi) __W,
							 (__mmask64) __U);
}

extern __inline__ __m512i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_maskz_cvt2bf16_uf8 (__mmask64 __U, __m512bh __A, __m512bh __B)
{
  return (__m512i) __builtin_ia32_vcvt2bf162uf8512_mask ((__v32bf) __A,
							 (__v32bf) __B,
							 (__v64qi)(__m512i)
							 _mm512_setzero_si512 (),
							 (__mmask64) __U);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_cvts_2bf16_uf8 (__m128bh __A, __m128bh __B)
{
  return (__m128i) __builtin_ia32_vcvt2bf162uf8s128_mask ((__v8bf) __A,
							  (__v8bf) __B,
							  (__v16qi)(__m128i)
							  _mm_undefined_si128 (),
							  (__mmask16) -1);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_mask_cvts_2bf16_uf8 (__m128i __W, __mmask16 __U,
			 __m128bh __A, __m128bh __B)
{
  return (__m128i) __builtin_ia32_vcvt2bf162uf8s128_mask ((__v8bf) __A,
							  (__v8bf) __B,
							  (__v16qi) __W,
							  (__mmask16) __U);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_maskz_cvts_2bf16_uf8 (__mmask16 __U, __m128bh __A, __m128bh __B)
{
  return (__m128i) __builtin_ia32_vcvt2bf162uf8s128_mask ((__v8bf) __A,
							  (__v8bf) __B,
							  (__v16qi)(__m128i)
							  _mm_setzero_si128 (),
							  (__mmask16) __U);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_cvts_2bf16_uf8 (__m256bh __A, __m256bh __B)
{
  return (__m256i) __builtin_ia32_vcvt2bf162uf8s256_mask ((__v16bf) __A,
							  (__v16bf) __B,
							  (__v32qi)(__m256i)
							  _mm256_undefined_si256 (),
							  (__mmask32) -1);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_mask_cvts_2bf16_uf8 (__m256i __W, __mmask32 __U,
			    __m256bh __A, __m256bh __B)
{
  return (__m256i) __builtin_ia32_vcvt2bf162uf8s256_mask ((__v16bf) __A,
							  (__v16bf) __B,
							  (__v32qi) __W,
							  (__mmask32) __U);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_maskz_cvts_2bf16_uf8 (__mmask32 __U, __m256bh __A, __m256bh __B)
{
  return (__m256i) __builtin_ia32_vcvt2bf162uf8s256_mask ((__v16bf) __A,
							  (__v16bf) __B,
							  (__v32qi)(__m256i)
							  _mm256_setzero_si256 (),
							  (__mmask32) __U);
}

extern __inline__ __m512i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_cvts_2bf16_uf8 (__m512bh __A, __m512bh __B)
{
  return (__m512i) __builtin_ia32_vcvt2bf162uf8s512_mask ((__v32bf) __A,
							  (__v32bf) __B,
							  (__v64qi)(__m512i)
							  _mm512_undefined_si512 (),
							  (__mmask64) -1);
}

extern __inline__ __m512i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_mask_cvts_2bf16_uf8 (__m512i __W, __mmask64 __U,
			    __m512bh __A, __m512bh __B)
{
  return (__m512i) __builtin_ia32_vcvt2bf162uf8s512_mask ((__v32bf) __A,
							  (__v32bf) __B,
							  (__v64qi) __W,
							  (__mmask64) __U);
}

extern __inline__ __m512i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_maskz_cvts_2bf16_uf8 (__mmask64 __U, __m512bh __A, __m512bh __B)
{
  return (__m512i) __builtin_ia32_vcvt2bf162uf8s512_mask ((__v32bf) __A,
							  (__v32bf) __B,
							  (__v64qi)(__m512i)
							  _mm512_setzero_si512 (),
							  (__mmask64) __U);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_cvtbf16_bf8 (__m128bh __A)
{
  return (__m128i) __builtin_ia32_vcvtbf162bf8128_mask ((__v8bf) __A,
							(__v16qi)(__m128i)
							_mm_undefined_si128 (),
							(__mmask8) -1);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_mask_cvtbf16_bf8 (__m128i __W, __mmask8 __U, __m128bh __A)
{
  return (__m128i) __builtin_ia32_vcvtbf162bf8128_mask ((__v8bf) __A,
							(__v16qi)(__m128i) __W,
							(__mmask8) __U);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_maskz_cvtbf16_bf8 (__mmask8 __U, __m128bh __A)
{
  return (__m128i) __builtin_ia32_vcvtbf162bf8128_mask ((__v8bf) __A,
							(__v16qi)(__m128i)
							_mm_setzero_si128 (),
							(__mmask8) __U);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_cvtbf16_bf8 (__m256bh __A)
{
  return (__m128i) __builtin_ia32_vcvtbf162bf8256_mask ((__v16bf) __A,
							(__v16qi)(__m128i)
							_mm_undefined_si128 (),
							(__mmask16) -1);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_mask_cvtbf16_bf8 (__m128i __W, __mmask16 __U, __m256bh __A)
{
  return (__m128i) __builtin_ia32_vcvtbf162bf8256_mask ((__v16bf) __A,
							(__v16qi)(__m128i) __W,
							(__mmask16) __U);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_maskz_cvtbf16_bf8 (__mmask16 __U, __m256bh __A)
{
  return (__m128i) __builtin_ia32_vcvtbf162bf8256_mask ((__v16bf) __A,
							(__v16qi)(__m128i)
							_mm_setzero_si128 (),
							(__mmask16) __U);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_cvtbf16_bf8 (__m512bh __A)
{
  return (__m256i) __builtin_ia32_vcvtbf162bf8512_mask ((__v32bf) __A,
							(__v32qi) (__m256i)
							_mm256_undefined_si256 (),
							(__mmask32) -1);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_mask_cvtbf16_bf8 (__m256i __W, __mmask32 __U, __m512bh __A)
{
  return (__m256i) __builtin_ia32_vcvtbf162bf8512_mask ((__v32bf) __A,
							(__v32qi) (__m256i) __W,
							(__mmask32) __U);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_maskz_cvtbf16_bf8 (__mmask32 __U, __m512bh __A)
{
  return (__m256i) __builtin_ia32_vcvtbf162bf8512_mask ((__v32bf) __A,
							(__v32qi) (__m256i)
							_mm256_setzero_si256 (),
							(__mmask32) __U);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_cvts_bf16_bf8 (__m128bh __A)
{
  return (__m128i) __builtin_ia32_vcvtbf162bf8s128_mask ((__v8bf) __A,
							 (__v16qi)(__m128i)
							 _mm_undefined_si128 (),
							 (__mmask8) -1);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_mask_cvts_bf16_bf8 (__m128i __W, __mmask8 __U, __m128bh __A)
{
  return (__m128i) __builtin_ia32_vcvtbf162bf8s128_mask ((__v8bf) __A,
							 (__v16qi)(__m128i) __W,
							 (__mmask8) __U);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_maskz_cvts_bf16_bf8 (__mmask8 __U, __m128bh __A)
{
  return (__m128i) __builtin_ia32_vcvtbf162bf8s128_mask ((__v8bf) __A,
							 (__v16qi)(__m128i)
							 _mm_setzero_si128 (),
							 (__mmask8) __U);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_cvts_bf16_bf8 (__m256bh __A)
{
  return (__m128i) __builtin_ia32_vcvtbf162bf8s256_mask ((__v16bf) __A,
							 (__v16qi)(__m128i)
							 _mm_undefined_si128 (),
							 (__mmask16) -1);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_mask_cvts_bf16_bf8 (__m128i __W, __mmask16 __U, __m256bh __A)
{
  return (__m128i) __builtin_ia32_vcvtbf162bf8s256_mask ((__v16bf) __A,
							 (__v16qi)(__m128i) __W,
							 (__mmask16) __U);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_maskz_cvts_bf16_bf8 (__mmask16 __U, __m256bh __A)
{
  return (__m128i) __builtin_ia32_vcvtbf162bf8s256_mask ((__v16bf) __A,
							 (__v16qi)(__m128i)
							 _mm_setzero_si128 (),
							 (__mmask16) __U);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_cvts_bf16_bf8 (__m512bh __A)
{
  return (__m256i) __builtin_ia32_vcvtbf162bf8s512_mask ((__v32bf) __A,
							 (__v32qi) (__m256i)
							 _mm256_undefined_si256 (),
							 (__mmask32) -1);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_mask_cvts_bf16_bf8 (__m256i __W, __mmask32 __U, __m512bh __A)
{
  return (__m256i) __builtin_ia32_vcvtbf162bf8s512_mask ((__v32bf) __A,
							 (__v32qi) (__m256i) __W,
							 (__mmask32) __U);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_maskz_cvts_bf16_bf8 (__mmask32 __U, __m512bh __A)
{
  return (__m256i) __builtin_ia32_vcvtbf162bf8s512_mask ((__v32bf) __A,
							 (__v32qi) (__m256i)
							 _mm256_setzero_si256 (),
							 (__mmask32) __U);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_cvtbf16_hf8 (__m128bh __A)
{
  return (__m128i) __builtin_ia32_vcvtbf162hf8128_mask ((__v8bf) __A,
							(__v16qi)(__m128i)
							_mm_undefined_si128 (),
							(__mmask8) -1);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_mask_cvtbf16_hf8 (__m128i __W, __mmask8 __U, __m128bh __A)
{
  return (__m128i) __builtin_ia32_vcvtbf162hf8128_mask ((__v8bf) __A,
							(__v16qi)(__m128i) __W,
							(__mmask8) __U);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_maskz_cvtbf16_hf8 (__mmask8 __U, __m128bh __A)
{
  return (__m128i) __builtin_ia32_vcvtbf162hf8128_mask ((__v8bf) __A,
							(__v16qi)(__m128i)
							_mm_setzero_si128 (),
							(__mmask8) __U);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_cvtbf16_hf8 (__m256bh __A)
{
  return (__m128i) __builtin_ia32_vcvtbf162hf8256_mask ((__v16bf) __A,
							(__v16qi)(__m128i)
							_mm_undefined_si128 (),
							(__mmask16) -1);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_mask_cvtbf16_hf8 (__m128i __W, __mmask16 __U, __m256bh __A)
{
  return (__m128i) __builtin_ia32_vcvtbf162hf8256_mask ((__v16bf) __A,
							(__v16qi)(__m128i) __W,
							(__mmask16) __U);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_maskz_cvtbf16_hf8 (__mmask16 __U, __m256bh __A)
{
  return (__m128i) __builtin_ia32_vcvtbf162hf8256_mask ((__v16bf) __A,
							(__v16qi)(__m128i)
							_mm_setzero_si128 (),
							(__mmask16) __U);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_cvtbf16_hf8 (__m512bh __A)
{
  return (__m256i) __builtin_ia32_vcvtbf162hf8512_mask ((__v32bf) __A,
							(__v32qi) (__m256i)
							_mm256_undefined_si256 (),
							(__mmask32) -1);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_mask_cvtbf16_hf8 (__m256i __W, __mmask32 __U, __m512bh __A)
{
  return (__m256i) __builtin_ia32_vcvtbf162hf8512_mask ((__v32bf) __A,
							(__v32qi)(__m256i) __W,
							(__mmask32) __U);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_maskz_cvtbf16_hf8 (__mmask32 __U, __m512bh __A)
{
  return (__m256i) __builtin_ia32_vcvtbf162hf8512_mask ((__v32bf) __A,
							(__v32qi) (__m256i)
							_mm256_setzero_si256 (),
							(__mmask32) __U);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_cvts_bf16_hf8 (__m128bh __A)
{
  return (__m128i) __builtin_ia32_vcvtbf162hf8s128_mask ((__v8bf) __A,
							 (__v16qi)(__m128i)
							 _mm_undefined_si128 (),
							 (__mmask8) -1);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_mask_cvts_bf16_hf8 (__m128i __W, __mmask8 __U, __m128bh __A)
{
  return (__m128i) __builtin_ia32_vcvtbf162hf8s128_mask ((__v8bf) __A,
							 (__v16qi)(__m128i) __W,
							 (__mmask8) __U);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_maskz_cvts_bf16_hf8 (__mmask8 __U, __m128bh __A)
{
  return (__m128i) __builtin_ia32_vcvtbf162hf8s128_mask ((__v8bf) __A,
							 (__v16qi)(__m128i)
							 _mm_setzero_si128 (),
							 (__mmask8) __U);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_cvts_bf16_hf8 (__m256bh __A)
{
  return (__m128i) __builtin_ia32_vcvtbf162hf8s256_mask ((__v16bf) __A,
							 (__v16qi)(__m128i)
							 _mm_undefined_si128 (),
							 (__mmask16) -1);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_mask_cvts_bf16_hf8 (__m128i __W, __mmask16 __U, __m256bh __A)
{
  return (__m128i) __builtin_ia32_vcvtbf162hf8s256_mask ((__v16bf) __A,
							 (__v16qi)(__m128i) __W,
							 (__mmask16) __U);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_maskz_cvts_bf16_hf8 (__mmask16 __U, __m256bh __A)
{
  return (__m128i) __builtin_ia32_vcvtbf162hf8s256_mask ((__v16bf) __A,
							 (__v16qi)(__m128i)
							 _mm_setzero_si128 (),
							 (__mmask16) __U);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_cvts_bf16_hf8 (__m512bh __A)
{
  return (__m256i) __builtin_ia32_vcvtbf162hf8s512_mask ((__v32bf) __A,
							 (__v32qi) (__m256i)
							 _mm256_undefined_si256 (),
							 (__mmask32) -1);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_mask_cvts_bf16_hf8 (__m256i __W, __mmask32 __U, __m512bh __A)
{
  return (__m256i) __builtin_ia32_vcvtbf162hf8s512_mask ((__v32bf) __A,
							 (__v32qi) (__m256i) __W,
							 (__mmask32) __U);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_maskz_cvts_bf16_hf8 (__mmask32 __U, __m512bh __A)
{
  return (__m256i) __builtin_ia32_vcvtbf162hf8s512_mask ((__v32bf) __A,
							 (__v32qi) (__m256i)
							 _mm256_setzero_si256 (),
							 (__mmask32) __U);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_cvtbf16_uf8 (__m128bh __A)
{
  return (__m128i) __builtin_ia32_vcvtbf162uf8128_mask ((__v8bf) __A,
							(__v16qi)(__m128i)
							_mm_undefined_si128 (),
							(__mmask8) -1);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_mask_cvtbf16_uf8 (__m128i __W, __mmask8 __U, __m128bh __A)
{
  return (__m128i) __builtin_ia32_vcvtbf162uf8128_mask ((__v8bf) __A,
							(__v16qi)(__m128i) __W,
							(__mmask8) __U);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_maskz_cvtbf16_uf8 (__mmask8 __U, __m128bh __A)
{
  return (__m128i) __builtin_ia32_vcvtbf162uf8128_mask ((__v8bf) __A,
							(__v16qi)(__m128i)
							_mm_setzero_si128 (),
							(__mmask8) __U);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_cvtbf16_uf8 (__m256bh __A)
{
  return (__m128i) __builtin_ia32_vcvtbf162uf8256_mask ((__v16bf) __A,
							(__v16qi)(__m128i)
							_mm_undefined_si128 (),
							(__mmask16) -1);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_mask_cvtbf16_uf8 (__m128i __W, __mmask16 __U, __m256bh __A)
{
  return (__m128i) __builtin_ia32_vcvtbf162uf8256_mask ((__v16bf) __A,
							(__v16qi)(__m128i) __W,
							(__mmask16) __U);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_maskz_cvtbf16_uf8 (__mmask16 __U, __m256bh __A)
{
  return (__m128i) __builtin_ia32_vcvtbf162uf8256_mask ((__v16bf) __A,
							(__v16qi)(__m128i)
							_mm_setzero_si128 (),
							(__mmask16) __U);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_cvtbf16_uf8 (__m512bh __A)
{
  return (__m256i) __builtin_ia32_vcvtbf162uf8512_mask ((__v32bf) __A,
							(__v32qi) (__m256i)
							_mm256_undefined_si256 (),
							(__mmask32) -1);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_mask_cvtbf16_uf8 (__m256i __W, __mmask32 __U, __m512bh __A)
{
  return (__m256i) __builtin_ia32_vcvtbf162uf8512_mask ((__v32bf) __A,
							(__v32qi)(__m256i) __W,
							(__mmask32) __U);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_maskz_cvtbf16_uf8 (__mmask32 __U, __m512bh __A)
{
  return (__m256i) __builtin_ia32_vcvtbf162uf8512_mask ((__v32bf) __A,
							(__v32qi) (__m256i)
							_mm256_setzero_si256 (),
							(__mmask32) __U);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_cvts_bf16_uf8 (__m128bh __A)
{
  return (__m128i) __builtin_ia32_vcvtbf162uf8s128_mask ((__v8bf) __A,
							 (__v16qi)(__m128i)
							 _mm_undefined_si128 (),
							 (__mmask8) -1);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_mask_cvts_bf16_uf8 (__m128i __W, __mmask8 __U, __m128bh __A)
{
  return (__m128i) __builtin_ia32_vcvtbf162uf8s128_mask ((__v8bf) __A,
							 (__v16qi)(__m128i) __W,
							 (__mmask8) __U);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_maskz_cvts_bf16_uf8 (__mmask8 __U, __m128bh __A)
{
  return (__m128i) __builtin_ia32_vcvtbf162uf8s128_mask ((__v8bf) __A,
							 (__v16qi)(__m128i)
							 _mm_setzero_si128 (),
							 (__mmask8) __U);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_cvts_bf16_uf8 (__m256bh __A)
{
  return (__m128i) __builtin_ia32_vcvtbf162uf8s256_mask ((__v16bf) __A,
							 (__v16qi)(__m128i)
							 _mm_undefined_si128 (),
							 (__mmask16) -1);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_mask_cvts_bf16_uf8 (__m128i __W, __mmask16 __U, __m256bh __A)
{
  return (__m128i) __builtin_ia32_vcvtbf162uf8s256_mask ((__v16bf) __A,
							 (__v16qi)(__m128i) __W,
							 (__mmask16) __U);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_maskz_cvts_bf16_uf8 (__mmask16 __U, __m256bh __A)
{
  return (__m128i) __builtin_ia32_vcvtbf162uf8s256_mask ((__v16bf) __A,
							 (__v16qi)(__m128i)
							 _mm_setzero_si128 (),
							 (__mmask16) __U);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_cvts_bf16_uf8 (__m512bh __A)
{
  return (__m256i) __builtin_ia32_vcvtbf162uf8s512_mask ((__v32bf) __A,
							 (__v32qi) (__m256i)
							 _mm256_undefined_si256 (),
							 (__mmask32) -1);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_mask_cvts_bf16_uf8 (__m256i __W, __mmask32 __U, __m512bh __A)
{
  return (__m256i) __builtin_ia32_vcvtbf162uf8s512_mask ((__v32bf) __A,
							 (__v32qi) (__m256i) __W,
							 (__mmask32) __U);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_maskz_cvts_bf16_uf8 (__mmask32 __U, __m512bh __A)
{
  return (__m256i) __builtin_ia32_vcvtbf162uf8s512_mask ((__v32bf) __A,
							 (__v32qi) (__m256i)
							 _mm256_setzero_si256 (),
							 (__mmask32) __U);
}

extern __inline__ __m128bh
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_cvtbf8_pbh (__m128i __A)
{
  return (__m128bh) __builtin_ia32_vcvtbf82bf16128_mask ((__v16qi) __A,
							 (__v8bf)(__m128bh)
							 _mm_undefined_pbh (),
							 (__mmask8) -1);
}

extern __inline__ __m128bh
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_mask_cvtbf8_pbh (__m128bh __W, __mmask8 __U, __m128i __A)
{
  return (__m128bh) __builtin_ia32_vcvtbf82bf16128_mask ((__v16qi) __A,
							 (__v8bf)(__m128bh) __W,
							 (__mmask8) __U);
}

extern __inline__ __m128bh
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_maskz_cvtbf8_pbh (__mmask8 __U, __m128i __A)
{
  return (__m128bh) __builtin_ia32_vcvtbf82bf16128_mask ((__v16qi) __A,
							 (__v8bf)(__m128bh)
							 _mm_setzero_pbh (),
							 (__mmask8) __U);
}

extern __inline__ __m256bh
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_cvtbf8_pbh (__m128i __A)
{
  return (__m256bh) __builtin_ia32_vcvtbf82bf16256_mask ((__v16qi) __A,
							 (__v16bf)(__m256bh)
							 _mm256_undefined_pbh (),
							 (__mmask16) -1);
}

extern __inline__ __m256bh
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_mask_cvtbf8_pbh (__m256bh __W, __mmask16 __U, __m128i __A)
{
  return (__m256bh) __builtin_ia32_vcvtbf82bf16256_mask ((__v16qi) __A,
							 (__v16bf)(__m256bh) __W,
							 (__mmask16) __U);
}

extern __inline__ __m256bh
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_maskz_cvtbf8_pbh (__mmask16 __U, __m128i __A)
{
  return (__m256bh) __builtin_ia32_vcvtbf82bf16256_mask ((__v16qi) __A,
							 (__v16bf)(__m256bh)
							 _mm256_setzero_pbh (),
							 (__mmask16) __U);
}

extern __inline__ __m512bh
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_cvtbf8_pbh (__m256i __A)
{
  return (__m512bh) __builtin_ia32_vcvtbf82bf16512_mask ((__v32qi) __A,
							 (__v32bf) (__m512bh)
							 _mm512_undefined_pbh (),
							 (__mmask32) -1);
}

extern __inline__ __m512bh
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_mask_cvtbf8_pbh (__m512bh __W, __mmask32 __U, __m256i __A)
{
  return (__m512bh) __builtin_ia32_vcvtbf82bf16512_mask ((__v32qi) __A,
							 (__v32bf) (__m512bh) __W,
							 (__mmask32) __U);
}

extern __inline__ __m512bh
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_maskz_cvtbf8_pbh (__mmask32 __U, __m256i __A)
{
  return (__m512bh) __builtin_ia32_vcvtbf82bf16512_mask ((__v32qi) __A,
							 (__v32bf) (__m512bh)
							 _mm512_setzero_pbh (),
							 (__mmask32) __U);
}

#ifdef __DISABLE_AVX10_3__
#undef __DISABLE_AVX10_3__
#pragma GCC pop_options
#endif /* __DISABLE_AVX10_3__ */

#endif /* __AVX10_3CVTBF16INTRIN_H_INCLUDED */
