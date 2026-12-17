/* Copyright (C) 2019-2026 Free Software Foundation, Inc.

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

#ifndef _IMMINTRIN_H_INCLUDED
#error "Never use <avx512bf16intrin.h> directly; include <immintrin.h> instead."
#endif

#ifndef _AVX512BF16INTRIN_H_INCLUDED
#define _AVX512BF16INTRIN_H_INCLUDED

#if !defined (__AVX512BF16__)
#pragma GCC push_options
#pragma GCC target("avx512bf16")
#define __DISABLE_AVX512BF16__
#endif /* __AVX512BF16__ */

/* Convert One BF16 Data to One Single Float Data.  */
extern __inline float
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_cvtsbh_ss (__bf16 __A)
{
  return __builtin_ia32_cvtbf2sf (__A);
}

/* Internal data types for implementing the intrinsics.  */
typedef __bf16 __v32bf __attribute__ ((__vector_size__ (64)));

/* The Intel API is flexible enough that we must allow aliasing with other
   vector types, and their scalar components.  */
typedef __bf16 __m512bh __attribute__ ((__vector_size__ (64), __may_alias__));

extern __inline __m128bh
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_set_pbh (__bf16 __A7, __bf16 __A6, __bf16 __A5,
	     __bf16 __A4, __bf16 __A3, __bf16 __A2,
	     __bf16 __A1, __bf16 __A0)
{
  return __extension__ (__m128bh)(__v8bf){ __A0, __A1, __A2, __A3,
					   __A4, __A5, __A6, __A7 };
}

extern __inline __m256bh
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_set_pbh (__bf16 __A15, __bf16 __A14, __bf16 __A13,
		__bf16 __A12, __bf16 __A11, __bf16 __A10,
		__bf16 __A9, __bf16 __A8, __bf16 __A7,
		__bf16 __A6, __bf16 __A5, __bf16 __A4,
		__bf16 __A3, __bf16 __A2, __bf16 __A1,
		__bf16 __A0)
{
  return __extension__ (__m256bh)(__v16bf){ __A0, __A1, __A2, __A3,
					    __A4, __A5, __A6, __A7,
					    __A8, __A9, __A10, __A11,
					    __A12, __A13, __A14, __A15 };
}

extern __inline __m512bh
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_set_pbh (__bf16 __A31, __bf16 __A30, __bf16 __A29,
		__bf16 __A28, __bf16 __A27, __bf16 __A26,
		__bf16 __A25, __bf16 __A24, __bf16 __A23,
		__bf16 __A22, __bf16 __A21, __bf16 __A20,
		__bf16 __A19, __bf16 __A18, __bf16 __A17,
		__bf16 __A16, __bf16 __A15, __bf16 __A14,
		__bf16 __A13, __bf16 __A12, __bf16 __A11,
		__bf16 __A10, __bf16 __A9, __bf16 __A8,
		__bf16 __A7, __bf16 __A6, __bf16 __A5,
		__bf16 __A4, __bf16 __A3, __bf16 __A2,
		__bf16 __A1, __bf16 __A0)
{
  return __extension__ (__m512bh)(__v32bf){ __A0, __A1, __A2, __A3,
					    __A4, __A5, __A6, __A7,
					    __A8, __A9, __A10, __A11,
					    __A12, __A13, __A14, __A15,
					    __A16, __A17, __A18, __A19,
					    __A20, __A21, __A22, __A23,
					    __A24, __A25, __A26, __A27,
					    __A28, __A29, __A30, __A31 };
}

extern __inline __m128bh
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_set1_pbh (__bf16 __A)
{
  return _mm_set_pbh (__A, __A, __A, __A, __A, __A, __A, __A);
}

extern __inline __m256bh
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_set1_pbh (__bf16 __A)
{
  return _mm256_set_pbh (__A, __A, __A, __A, __A, __A, __A, __A,
			 __A, __A, __A, __A, __A, __A, __A, __A);
}

extern __inline __m512bh
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_set1_pbh (__bf16 __A)
{
  return _mm512_set_pbh (__A, __A, __A, __A, __A, __A, __A, __A,
			 __A, __A, __A, __A, __A, __A, __A, __A,
			 __A, __A, __A, __A, __A, __A, __A, __A,
			 __A, __A, __A, __A, __A, __A, __A, __A);
}

extern __inline __m128bh
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_setzero_pbh (void)
{
  return _mm_set1_pbh ((__bf16) 0.0f);
}

extern __inline __m256bh
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_setzero_pbh (void)
{
  return _mm256_set1_pbh ((__bf16) 0.0f);
}

extern __inline __m512bh
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_setzero_pbh (void)
{
  return _mm512_set1_pbh ((__bf16) 0.0f);
}

extern __inline __m128bh
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_undefined_pbh (void)
{
#pragma GCC diagnostic push
#pragma GCC diagnostic ignored "-Winit-self"
  __m128bh __Y = __Y;
#pragma GCC diagnostic pop
  return __Y;
}

extern __inline __m256bh
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_undefined_pbh (void)
{
#pragma GCC diagnostic push
#pragma GCC diagnostic ignored "-Winit-self"
  __m256bh __Y = __Y;
#pragma GCC diagnostic pop
  return __Y;
}

extern __inline __m512bh
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_undefined_pbh (void)
{
#pragma GCC diagnostic push
#pragma GCC diagnostic ignored "-Winit-self"
  __m512bh __Y = __Y;
#pragma GCC diagnostic pop
  return __Y;
}

/* vcvtne2ps2bf16 */

extern __inline __m512bh
__attribute__((__gnu_inline__, __always_inline__, __artificial__))
_mm512_cvtne2ps_pbh (__m512 __A, __m512 __B)
{
  return (__m512bh)__builtin_ia32_cvtne2ps2bf16_v32bf(__A, __B);
}

extern __inline __m512bh
__attribute__((__gnu_inline__, __always_inline__, __artificial__))
_mm512_mask_cvtne2ps_pbh (__m512bh __A, __mmask32 __B, __m512 __C, __m512 __D)
{
  return (__m512bh)__builtin_ia32_cvtne2ps2bf16_v32bf_mask(__C, __D, __A, __B);
}

extern __inline __m512bh
__attribute__((__gnu_inline__, __always_inline__, __artificial__))
_mm512_maskz_cvtne2ps_pbh (__mmask32 __A, __m512 __B, __m512 __C)
{
  return (__m512bh)__builtin_ia32_cvtne2ps2bf16_v32bf_maskz(__B, __C, __A);
}

/* vcvtneps2bf16 */

extern __inline __m256bh
__attribute__((__gnu_inline__, __always_inline__, __artificial__))
_mm512_cvtneps_pbh (__m512 __A)
{
  return (__m256bh)__builtin_ia32_cvtneps2bf16_v16sf(__A);
}

extern __inline __m256bh
__attribute__((__gnu_inline__, __always_inline__, __artificial__))
_mm512_mask_cvtneps_pbh (__m256bh __A, __mmask16 __B, __m512 __C)
{
  return (__m256bh)__builtin_ia32_cvtneps2bf16_v16sf_mask(__C, __A, __B);
}

extern __inline __m256bh
__attribute__((__gnu_inline__, __always_inline__, __artificial__))
_mm512_maskz_cvtneps_pbh (__mmask16 __A, __m512 __B)
{
  return (__m256bh)__builtin_ia32_cvtneps2bf16_v16sf_maskz(__B, __A);
}

/* vdpbf16ps */

extern __inline __m512
__attribute__((__gnu_inline__, __always_inline__, __artificial__))
_mm512_dpbf16_ps (__m512 __A, __m512bh __B, __m512bh __C)
{
  return (__m512)__builtin_ia32_dpbf16ps_v16sf(__A, __B, __C);
}

extern __inline __m512
__attribute__((__gnu_inline__, __always_inline__, __artificial__))
_mm512_mask_dpbf16_ps (__m512 __A, __mmask16 __B, __m512bh __C, __m512bh __D)
{
  return (__m512)__builtin_ia32_dpbf16ps_v16sf_mask(__A, __C, __D, __B);
}

extern __inline __m512
__attribute__((__gnu_inline__, __always_inline__, __artificial__))
_mm512_maskz_dpbf16_ps (__mmask16 __A, __m512 __B, __m512bh __C, __m512bh __D)
{
  return (__m512)__builtin_ia32_dpbf16ps_v16sf_maskz(__B, __C, __D, __A);
}

extern __inline __m512
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_cvtpbh_ps (__m256bh __A)
{
  return (__m512)_mm512_castsi512_ps ((__m512i)_mm512_slli_epi32 (
	 (__m512i)_mm512_cvtepi16_epi32 ((__m256i)__A), 16));
}

extern __inline __m512
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_maskz_cvtpbh_ps (__mmask16 __U, __m256bh __A)
{
  return (__m512)_mm512_castsi512_ps ((__m512i) _mm512_slli_epi32 (
	 (__m512i)_mm512_maskz_cvtepi16_epi32 (
	 (__mmask16)__U, (__m256i)__A), 16));
}

extern __inline __m512
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_mask_cvtpbh_ps (__m512 __S, __mmask16 __U, __m256bh __A)
{
  return (__m512)_mm512_castsi512_ps ((__m512i)(_mm512_mask_slli_epi32 (
	 (__m512i)__S, (__mmask16)__U,
	 (__m512i)_mm512_cvtepi16_epi32 ((__m256i)__A), 16)));
}

#ifdef __DISABLE_AVX512BF16__
#undef __DISABLE_AVX512BF16__
#pragma GCC pop_options
#endif /* __DISABLE_AVX512BF16_512__ */

#endif /* _AVX512BF16INTRIN_H_INCLUDED */
