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
#error "Never use <avx10vpmldsabflydqintrin.h> directly; include <immintrin.h> instead."
#endif

#ifndef _AVX10VPMLDSABFLYDQINTRIN_H_INCLUDED
#define _AVX10VPMLDSABFLYDQINTRIN_H_INCLUDED

#if !defined(__AVX10VPMLDSABFLYDQ__)
#pragma GCC push_options
#pragma GCC target("avx10vpmldsabflydq")
#define __DISABLE_AVX10VPMLDSABFLYDQ__
#endif /* __AVX10VPMLDSABFLYDQ__ */

#ifdef __OPTIMIZE__
extern __inline __m128i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm_mldsabflydq_epi32 (__m128i __A, __m128i __B, __m128i __C, const int __M)
{
  return (__m128i) __builtin_ia32_mldsabflydq128 ((__v4si) __A,
						  (__v4si) __B,
						  (__v4si) __C,
						  __M);
}

extern __inline __m256i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm256_mldsabflydq_epi32 (__m256i __A, __m256i __B, __m256i __C, const int __M)
{
  return (__m256i) __builtin_ia32_mldsabflydq256 ((__v8si) __A,
						  (__v8si) __B,
						  (__v8si) __C,
						  __M);
}

extern __inline __m512i
__attribute__ ((__gnu_inline__, __always_inline__, __artificial__))
_mm512_mldsabflydq_epi32 (__m512i __A, __m512i __B, __m512i __C, const int __M)
{
  return (__m512i) __builtin_ia32_mldsabflydq512 ((__v16si) __A,
						  (__v16si) __B,
						  (__v16si) __C,
						  __M);
}

#else
#define _mm_mldsabflydq_epi32(A, B, C, M)			\
  ((__m128i) __builtin_ia32_mldsabflydq128 ((__v4si)(__m128i)(A),	\
					    (__v4si)(__m128i)(B),	\
					    (__v4si)(__m128i)(C),	\
					    (int)(M)))

#define _mm256_mldsabflydq_epi32(A, B, C, M)			\
  ((__m256i) __builtin_ia32_mldsabflydq256 ((__v8si)(__m256i)(A),	\
					    (__v8si)(__m256i)(B),	\
					    (__v8si)(__m256i)(C),	\
					    (int)(M)))

#define _mm512_mldsabflydq_epi32(A, B, C, M)				\
  ((__m512i) __builtin_ia32_mldsabflydq512 ((__v16si)(__m512i)(A),	\
					    (__v16si)(__m512i)(B),	\
					    (__v16si)(__m512i)(C),	\
					    (int)(M)))
#endif

#ifdef __DISABLE_AVX10VPMLDSABFLYDQ__
#undef __DISABLE_AVX10VPMLDSABFLYDQ__
#pragma GCC pop_options
#endif /* __DISABLE_AVX10VPMLDSABFLYDQ__ */

#endif /* __AVX10VPMLDSABFLYDQINTRIN_H_INCLUDED */
