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
#error "Never use <avx10_3int4fp4intrin.h> directly; include <immintrin.h> instead."
#endif

#ifndef _AVX10_3INT4FP4INTRIN_H_INCLUDED
#define _AVX10_3INT4FP4INTRIN_H_INCLUDED

#if !defined(__AVX10_3__)
#pragma GCC push_options
#pragma GCC target("avx10.3")
#define __DISABLE_AVX10_3__
#endif /* __AVX10_3__ */

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_cvts_2bf16_bf4 (__m128bh __A, __m128bh __B)
{
  return (__m128i) __builtin_ia32_vcvt2bf162bf4s128 ((__v8bf) __A,
						     (__v8bf) __B);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_cvts_2bf16_bf4 (__m256bh __A, __m256bh __B)
{
  return (__m128i) __builtin_ia32_vcvt2bf162bf4s256 ((__v16bf) __A,
						     (__v16bf) __B);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_cvts_2bf16_bf4 (__m512bh __A, __m512bh __B)
{
  return (__m256i) __builtin_ia32_vcvt2bf162bf4s512 ((__v32bf) __A,
						     (__v32bf) __B);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_cvts_bf16_bf4 (__m128bh __A)
{
  return (__m128i) __builtin_ia32_vcvtbf162bf4s128 ((__v8bf) __A);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_cvts_bf16_bf4 (__m256bh __A)
{
  return (__m128i) __builtin_ia32_vcvtbf162bf4s256 ((__v16bf) __A);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_cvts_bf16_bf4 (__m512bh __A)
{
  return (__m128i) __builtin_ia32_vcvtbf162bf4s512 ((__v32bf) __A);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_cvts_2ph_bf4 (__m128h __A, __m128h __B)
{
  return (__m128i) __builtin_ia32_vcvt2ph2bf4s128 ((__v8hf) __A,
						   (__v8hf) __B);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_cvts_2ph_bf4 (__m256h __A, __m256h __B)
{
  return (__m128i) __builtin_ia32_vcvt2ph2bf4s256 ((__v16hf) __A,
						   (__v16hf) __B);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_cvts_2ph_bf4 (__m512h __A, __m512h __B)
{
  return (__m256i) __builtin_ia32_vcvt2ph2bf4s512 ((__v32hf) __A,
						   (__v32hf) __B);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_cvts_ph_bf4 (__m128h __A)
{
  return (__m128i) __builtin_ia32_vcvtph2bf4s128 ((__v8hf) __A);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_cvts_ph_bf4 (__m256h __A)
{
  return (__m128i) __builtin_ia32_vcvtph2bf4s256 ((__v16hf) __A);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_cvts_ph_bf4 (__m512h __A)
{
  return (__m128i) __builtin_ia32_vcvtph2bf4s512 ((__v32hf) __A);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_cvts_2bf16_epi4 (__m128bh __A, __m128bh __B)
{
  return (__m128i) __builtin_ia32_vcvt2bf162sns128 ((__v8bf) __A,
						    (__v8bf) __B);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_cvts_2bf16_epi4 (__m256bh __A, __m256bh __B)
{
  return (__m128i) __builtin_ia32_vcvt2bf162sns256 ((__v16bf) __A,
						    (__v16bf) __B);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_cvts_2bf16_epi4 (__m512bh __A, __m512bh __B)
{
  return (__m256i) __builtin_ia32_vcvt2bf162sns512 ((__v32bf) __A,
						    (__v32bf) __B);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_cvts_bf16_epi4 (__m128bh __A)
{
  return (__m128i) __builtin_ia32_vcvtbf162sns128 ((__v8bf) __A);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_cvts_bf16_epi4 (__m256bh __A)
{
  return (__m128i) __builtin_ia32_vcvtbf162sns256 ((__v16bf) __A);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_cvts_bf16_epi4 (__m512bh __A)
{
  return (__m128i) __builtin_ia32_vcvtbf162sns512 ((__v32bf) __A);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_cvts_2bf16_epu4 (__m128bh __A, __m128bh __B)
{
  return (__m128i) __builtin_ia32_vcvt2bf162uns128 ((__v8bf) __A,
						    (__v8bf) __B);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_cvts_2bf16_epu4 (__m256bh __A, __m256bh __B)
{
  return (__m128i) __builtin_ia32_vcvt2bf162uns256 ((__v16bf) __A,
						    (__v16bf) __B);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_cvts_2bf16_epu4 (__m512bh __A, __m512bh __B)
{
  return (__m256i) __builtin_ia32_vcvt2bf162uns512 ((__v32bf) __A,
						    (__v32bf) __B);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_cvts_bf16_epu4 (__m128bh __A)
{
  return (__m128i) __builtin_ia32_vcvtbf162uns128 ((__v8bf) __A);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_cvts_bf16_epu4 (__m256bh __A)
{
  return (__m128i) __builtin_ia32_vcvtbf162uns256 ((__v16bf) __A);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_cvts_bf16_epu4 (__m512bh __A)
{
  return (__m128i) __builtin_ia32_vcvtbf162uns512 ((__v32bf) __A);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_cvts_2ph_epi4 (__m128h __A, __m128h __B)
{
  return (__m128i) __builtin_ia32_vcvt2ph2sns128 ((__v8hf) __A,
						  (__v8hf) __B);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_cvts_2ph_epi4 (__m256h __A, __m256h __B)
{
  return (__m128i) __builtin_ia32_vcvt2ph2sns256 ((__v16hf) __A,
						  (__v16hf) __B);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_cvts_2ph_epi4 (__m512h __A, __m512h __B)
{
  return (__m256i) __builtin_ia32_vcvt2ph2sns512 ((__v32hf) __A,
						  (__v32hf) __B);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_cvts_ph_epi4 (__m128h __A)
{
  return (__m128i) __builtin_ia32_vcvtph2sns128 ((__v8hf) __A);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_cvts_ph_epi4 (__m256h __A)
{
  return (__m128i) __builtin_ia32_vcvtph2sns256 ((__v16hf) __A);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_cvts_ph_epi4 (__m512h __A)
{
  return (__m128i) __builtin_ia32_vcvtph2sns512 ((__v32hf) __A);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_cvts_2ph_epu4 (__m128h __A, __m128h __B)
{
  return (__m128i) __builtin_ia32_vcvt2ph2uns128 ((__v8hf) __A,
						  (__v8hf) __B);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_cvts_2ph_epu4 (__m256h __A, __m256h __B)
{
  return (__m128i) __builtin_ia32_vcvt2ph2uns256 ((__v16hf) __A,
						  (__v16hf) __B);
}

extern __inline__ __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_cvts_2ph_epu4 (__m512h __A, __m512h __B)
{
  return (__m256i) __builtin_ia32_vcvt2ph2uns512 ((__v32hf) __A,
						  (__v32hf) __B);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_cvts_ph_epu4 (__m128h __A)
{
  return (__m128i) __builtin_ia32_vcvtph2uns128 ((__v8hf) __A);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_cvts_ph_epu4 (__m256h __A)
{
  return (__m128i) __builtin_ia32_vcvtph2uns256 ((__v16hf) __A);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_cvts_ph_epu4 (__m512h __A)
{
  return (__m128i) __builtin_ia32_vcvtph2uns512 ((__v32hf) __A);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_cvts_biasbf16_bf4 (__m128i __A, __m128bh __B)
{
  return (__m128i) __builtin_ia32_vcvtbiasbf162bf4s128 ((__v16qi) __A,
							(__v8bf) __B);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_cvts_biasbf16_bf4 (__m256i __A, __m256bh __B)
{
  return (__m128i) __builtin_ia32_vcvtbiasbf162bf4s256 ((__v32qi) __A,
							(__v16bf) __B);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_cvts_biasbf16_bf4 (__m512i __A, __m512bh __B)
{
  return (__m128i) __builtin_ia32_vcvtbiasbf162bf4s512 ((__v64qi) __A,
							(__v32bf) __B);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_cvts_biasph_bf4 (__m128i __A, __m128h __B)
{
  return (__m128i) __builtin_ia32_vcvtbiasph2bf4s128 ((__v16qi) __A,
						      (__v8hf) __B);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_cvts_biasph_bf4 (__m256i __A, __m256h __B)
{
  return (__m128i) __builtin_ia32_vcvtbiasph2bf4s256 ((__v32qi) __A,
						      (__v16hf) __B);
}

extern __inline__ __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_cvts_biasph_bf4 (__m512i __A, __m512h __B)
{
  return (__m128i) __builtin_ia32_vcvtbiasph2bf4s512 ((__v64qi) __A,
						      (__v32hf) __B);
}

#ifdef __DISABLE_AVX10_3__
#undef __DISABLE_AVX10_3__
#pragma GCC pop_options
#endif /* __DISABLE_AVX10_3__ */

#endif /* __AVX10_3INT4FP4INTRIN_H_INCLUDED */
