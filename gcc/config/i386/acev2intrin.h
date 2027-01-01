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
#error "Never use <acev2intrin.h> directly; include <immintrin.h> instead."
#endif

#ifndef _ACEV2INTRIN_H_INCLUDED
#define _ACEV2INTRIN_H_INCLUDED

#if !defined(__ACEV2__)
#pragma GCC push_options
#pragma GCC target("acev2")
#define __DISABLE_ACEV2__
#endif /* __ACEV2__ */

#if defined(__x86_64__)

#ifdef __OPTIMIZE__
extern __inline void
__attribute__((__gnu_inline__, __always_inline__, __artificial__))
_tile_op4mxbsu_ps (const int __W, __m512i __A, __m512i __B, const int __C)
{
  __builtin_ia32_top4mxbsups (__W, (__v64qi) __A, (__v64qi) __B, __C);
}

extern __inline void
__attribute__((__gnu_inline__, __always_inline__, __artificial__))
_tile_op4mxbus_ps (const int __W, __m512i __A, __m512i __B, const int __C)
{
  __builtin_ia32_top4mxbusps (__W, (__v64qi) __A, (__v64qi) __B, __C);
}

extern __inline void
__attribute__((__gnu_inline__, __always_inline__, __artificial__))
_tile_op4mxbuu_ps (const int __W, __m512i __A, __m512i __B, const int __C)
{
  __builtin_ia32_top4mxbuups (__W, (__v64qi) __A, (__v64qi) __B, __C);
}

extern __inline void
__attribute__((__gnu_inline__, __always_inline__, __artificial__))
_tile_op8fmxbf4_ps (const int __W, __m512i __A, __m512i __B, const int __C)
{
  __builtin_ia32_top8fmxbf4ps (__W, (__v64qi) __A, (__v64qi) __B, __C);
}

extern __inline void
__attribute__((__gnu_inline__, __always_inline__, __artificial__))
_tile_op8fmxnss_ps (const int __W, __m512i __A, __m512i __B, const int __C)
{
  __builtin_ia32_top8fmxnssps (__W, (__v64qi) __A, (__v64qi) __B, __C);
}

extern __inline void
__attribute__((__gnu_inline__, __always_inline__, __artificial__))
_tile_op8fmxnsu_ps (const int __W, __m512i __A, __m512i __B, const int __C)
{
  __builtin_ia32_top8fmxnsups (__W, (__v64qi) __A, (__v64qi) __B, __C);
}

extern __inline void
__attribute__((__gnu_inline__, __always_inline__, __artificial__))
_tile_op8fmxnus_ps (const int __W, __m512i __A, __m512i __B, const int __C)
{
  __builtin_ia32_top8fmxnusps (__W, (__v64qi) __A, (__v64qi) __B, __C);
}

extern __inline void
__attribute__((__gnu_inline__, __always_inline__, __artificial__))
_tile_op8fmxnuu_ps (const int __W, __m512i __A, __m512i __B, const int __C)
{
  __builtin_ia32_top8fmxnuups (__W, (__v64qi) __A, (__v64qi) __B, __C);
}

#else
#define _tile_op4mxbsu_ps(W, A, B, C)		\
  __builtin_ia32_top4mxbsups (W, (__v64qi) (A), (__v64qi) (B), C)

#define _tile_op4mxbus_ps(W, A, B, C)		\
  __builtin_ia32_top4mxbusps (W, (__v64qi) (A), (__v64qi) (B), C)

#define _tile_op4mxbuu_ps(W, A, B, C)		\
  __builtin_ia32_top4mxbuups (W, (__v64qi) (A), (__v64qi) (B), C)

#define _tile_op8fmxbf4_ps(W, A, B, C)		\
  __builtin_ia32_top8fmxbf4ps (W, (__v64qi) (A), (__v64qi) (B), C)

#define _tile_op8fmxnss_ps(W, A, B, C)		\
  __builtin_ia32_top8fmxnssps (W, (__v64qi) (A), (__v64qi) (B), C)

#define _tile_op8fmxnsu_ps(W, A, B, C)		\
  __builtin_ia32_top8fmxnsups (W, (__v64qi) (A), (__v64qi) (B), C)

#define _tile_op8fmxnus_ps(W, A, B, C)		\
  __builtin_ia32_top8fmxnusps (W, (__v64qi) (A), (__v64qi) (B), C)

#define _tile_op8fmxnuu_ps(W, A, B, C)		\
  __builtin_ia32_top8fmxnuups (W, (__v64qi) (A), (__v64qi) (B), C)

#endif /* __OPTIMIZE__ */

#endif /* __x86_64__ */

#ifdef __DISABLE_ACEV2__
#undef __DISABLE_ACEV2__
#pragma GCC pop_options
#endif /* __DISABLE_ACEV2__ */

#endif /* _ACEV2INTRIN_H_INCLUDED */
