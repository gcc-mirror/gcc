/* function_base declaration for XuanTie custom 'V' Extension for GNU compiler.
   Copyright (C) 2026-2027 Free Software Foundation, Inc.
   Contributed by Alibaba DAMO Academy XuanTie Team.

   This file is part of GCC.

   GCC is free software; you can redistribute it and/or modify it
   under the terms of the GNU General Public License as published by
   the Free Software Foundation; either version 3, or (at your option)
   any later version.

   GCC is distributed in the hope that it will be useful, but
   WITHOUT ANY WARRANTY; without even the implied warranty of
   MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
   General Public License for more details.

   You should have received a copy of the GNU General Public License
   along with GCC; see the file COPYING3.  If not see
   <http://www.gnu.org/licenses/>.  */

#ifndef GCC_XUANTIE_VECTOR_BUILTINS_BASES_H
#define GCC_XUANTIE_VECTOR_BUILTINS_BASES_H

namespace riscv_vector {

namespace bases {
/* XXTVarith */
extern const function_base *const xt_vgmulxor;
extern const function_base *const xt_vilo;
extern const function_base *const xt_vile;
extern const function_base *const xt_vcrcfoldr;
extern const function_base *const xt_vcrcfoldn;
/* XXTVcoder */
extern const function_base *const xt_vabd;
extern const function_base *const xt_vabdu;
extern const function_base *const xt_vaba;
extern const function_base *const xt_vabau;
extern const function_base *const xt_vabsmax;
extern const function_base *const xt_vfabd;
extern const function_base *const xt_vfabd_frm;
extern const function_base *const xt_vwabd;
extern const function_base *const xt_vwabdu;
extern const function_base *const xt_vwaba;
extern const function_base *const xt_vwabau;
}

} // end namespace riscv_vector

#endif
