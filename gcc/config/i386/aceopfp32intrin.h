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

#ifndef _IMMINTRIN_H_INCLUDED
#error "Never use <aceopfp32intrin.h> directly; include <immintrin.h> instead."
#endif

#ifndef _ACEOPFP32INTRIN_H_INCLUDED
#define _ACEOPFP32INTRIN_H_INCLUDED

#if !defined(__ACEOPFP32__)
#pragma GCC push_options
#pragma GCC target("aceopfp32")
#define __DISABLE_ACEOPFP32__
#endif /* __ACEOPFP32__ */

#if defined(__x86_64__)

#ifdef __OPTIMIZE__
extern __inline void
__attribute__((__gnu_inline__, __always_inline__, __artificial__))
_tile_op1ps (const int __W, __m512 __A, __m512 __B)
{
  __builtin_ia32_top1ps_round (__W, (__v16sf) __A, (__v16sf) __B,
			       _MM_FROUND_CUR_DIRECTION);
}

extern __inline void
__attribute__((__gnu_inline__, __always_inline__, __artificial__))
_tile_op1_round_ps (const int __W, __m512 __A, __m512 __B, const int __R)
{
  __builtin_ia32_top1ps_round (__W, (__v16sf) __A, (__v16sf) __B, __R);
}

#else
#define _tile_op1ps(W, A, B)					\
  __builtin_ia32_top1ps_round (W, (__v16sf) (A), (__v16sf) (B),	\
			 _MM_FROUND_CUR_DIRECTION)

#define _tile_op1_round_ps(W, A, B, R)				\
  __builtin_ia32_top1ps_round (W, (__v16sf) (A), (__v16sf) (B), (R))

#endif /* __OPTIMIZE__ */

#endif /* __x86_64__ */

#ifdef __DISABLE_ACEOPFP32__
#undef __DISABLE_ACEOPFP32__
#pragma GCC pop_options
#endif /* __DISABLE_ACEOPFP32__ */

#endif /* _ACEOPFP32INTRIN_H_INCLUDED */
