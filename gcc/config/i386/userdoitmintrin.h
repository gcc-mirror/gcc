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

#if !defined _X86GPRINTRIN_H_INCLUDED
#error "Never use <userdoitmintrin.h> directly; include <x86gprintrin.h> instead."
#endif

#ifndef _USER_DOITMINTRIN_H_INCLUDED
#define _USER_DOITMINTRIN_H_INCLUDED

#if !defined(__USER_DOITM__)
#pragma GCC push_options
#pragma GCC target("userdoitm")
#define __DISABLE_USER_DOITM__
#endif /* __USER_DOITM__ */

extern __inline unsigned int
__attribute__((__gnu_inline__, __always_inline__, __artificial__))
_readdoitm_u32 (void)
{
  return __builtin_ia32_rddoitm32 ();
}

extern __inline void
__attribute__((__gnu_inline__, __always_inline__, __artificial__))
_writedoitm_u32 (unsigned int __B)
{
  __builtin_ia32_wrdoitm32 (__B);
}

extern __inline void
__attribute__((__gnu_inline__, __always_inline__, __artificial__))
_setdoitm (void)
{
  __builtin_ia32_setdoitm ();
}

#ifdef __x86_64__
extern __inline unsigned long long
__attribute__((__gnu_inline__, __always_inline__, __artificial__))
_readdoitm_u64 (void)
{
  return __builtin_ia32_rddoitm64 ();
}

extern __inline void
__attribute__((__gnu_inline__, __always_inline__, __artificial__))
_writedoitm_u64 (unsigned long long __B)
{
  __builtin_ia32_wrdoitm64 (__B);
}
#endif

#ifdef __DISABLE_USER_DOITM__
#undef __DISABLE_USER_DOITM__
#pragma GCC pop_options
#endif /* __DISABLE_USER_DOITM__ */

#endif /* __USER_DOITMINTRIN_H_INCLUDED */
