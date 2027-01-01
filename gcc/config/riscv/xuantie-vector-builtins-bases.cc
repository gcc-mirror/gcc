/* function_base implementation for XuanTie custom 'V' Extension for GNU compiler.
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

#include "config.h"
#include "system.h"
#include "coretypes.h"
#include "tm.h"
#include "tree.h"
#include "rtl.h"
#include "tm_p.h"
#include "memmodel.h"
#include "insn-codes.h"
#include "optabs.h"
#include "recog.h"
#include "expr.h"
#include "basic-block.h"
#include "function.h"
#include "fold-const.h"
#include "gimple.h"
#include "gimple-iterator.h"
#include "gimplify.h"
#include "explow.h"
#include "emit-rtl.h"
#include "tree-vector-builder.h"
#include "rtx-vector-builder.h"
#include "riscv-vector-builtins.h"
#include "riscv-vector-builtins-shapes.h"
#include "xuantie-vector-builtins-bases.h"
#include "riscv-vector-builtins-bases.h"

using namespace riscv_vector;

namespace riscv_vector {

/* XXTVarith */
/* Implements xt.vgmulxor.vv/xt.vilo.vv/xt.vile.vv/xt.vcrcfoldr.vv
   xt.vcrcfoldn.vv.  */
template<int UNSPEC>
class xt_varith : public function_base
{
public:
  bool apply_mask_policy_p () const override { return false; }
  bool use_mask_predication_p () const override { return false; }
  bool has_merge_operand_p () const override
  {
    return (UNSPEC == UNSPEC_XT_VILE || UNSPEC == UNSPEC_XT_VILO);
  }
  rtx expand (function_expander &e) const override
  {
    return e.use_exact_insn (code_for_xt_pred (UNSPEC, e.vector_mode ()));
  }
};

/* XXTVcoder */
/* Implements xt.vabd.vv/xt.vabd.vx/xt.vabd.vi
   xt.vabdu.vv/xt.vabdu.vx/xt.vabdu.vi
   xt.vaba.vv/xt.vaba.vx/xt.vaba.vi
   xt.vabau.vv/xt.vabau.vx/xt.vabau.vi
   xt.vwabd.vv/xt.vwabd.vx/xt.vwabdu.vv/xt.vwabdu.vx
   xt.vwaba.vv/xt.vwaba.vx/xt.vwabau.vv/xt.vwabau.vx.  */
template<int UNSPEC, bool HAS_TARGET>
class xt_vcoder : public function_base
{
public:
  bool has_merge_operand_p () const override { return HAS_TARGET; }
  rtx expand (function_expander &e) const override
  {
    switch (e.op_info->op)
      {
      case OP_TYPE_vx:
	return e.use_exact_insn (code_for_xt_pred_vcoder_scalar (UNSPEC, e.vector_mode ()));
      case OP_TYPE_vf:
	return e.use_exact_insn (code_for_xt_pred_vcoder_scalar (UNSPEC, e.vector_mode ()));
      case OP_TYPE_vv:
	return e.use_exact_insn (code_for_xt_pred_vcoder (UNSPEC, e.vector_mode ()));
      default:
	gcc_unreachable ();
      }
  }
};

/* Implements xt.vfabd.vv/xt.vfabd.vf */
template <bool MAY_REQUIRE_FRM = false, enum frm_op_type FRM_OP = NO_FRM>
class xt_vcoder_float : public function_base
{
public:
  bool has_merge_operand_p () const override { return true; }
  bool has_rounding_mode_operand_p () const override
  {
    return FRM_OP == HAS_FRM;
  }

  bool may_require_frm_p () const override { return MAY_REQUIRE_FRM; }

  rtx expand (function_expander &e) const override
  {
    switch (e.op_info->op)
      {
      case OP_TYPE_vf:
	return e.use_exact_insn (code_for_xt_pred_vcoder_float_scalar (e.vector_mode ()));
      case OP_TYPE_vv:
	return e.use_exact_insn (code_for_xt_pred_vcoder_float (e.vector_mode ()));
      default:
	gcc_unreachable ();
      }
  }
};

/* XXTVarith */
static constexpr const xt_varith<UNSPEC_XT_VGMULXOR> xt_vgmulxor_obj;
static constexpr const xt_varith<UNSPEC_XT_VILO> xt_vilo_obj;
static constexpr const xt_varith<UNSPEC_XT_VILE> xt_vile_obj;
static constexpr const xt_varith<UNSPEC_XT_VCRCFOLDR> xt_vcrcfoldr_obj;
static constexpr const xt_varith<UNSPEC_XT_VCRCFOLDN> xt_vcrcfoldn_obj;
/* XXTVcoder */
static constexpr const xt_vcoder<UNSPEC_XT_VABD, true> xt_vabd_obj;
static constexpr const xt_vcoder<UNSPEC_XT_VABDU, true> xt_vabdu_obj;
static constexpr const xt_vcoder<UNSPEC_XT_VABA, false> xt_vaba_obj;
static constexpr const xt_vcoder<UNSPEC_XT_VABAU, false> xt_vabau_obj;
static constexpr const xt_vcoder<UNSPEC_XT_VABSMAX, true> xt_vabsmax_obj;
static constexpr const xt_vcoder_float<true> xt_vfabd_obj;
static constexpr const xt_vcoder_float<true, HAS_FRM> xt_vfabd_frm_obj;
static constexpr const xt_vcoder<UNSPEC_XT_VWABD, true> xt_vwabd_obj;
static constexpr const xt_vcoder<UNSPEC_XT_VWABDU, true> xt_vwabdu_obj;
static constexpr const xt_vcoder<UNSPEC_XT_VWABA, false> xt_vwaba_obj;
static constexpr const xt_vcoder<UNSPEC_XT_VWABAU, false> xt_vwabau_obj;

/* Declare the function base NAME, pointing it to an instance
   of class <NAME>_obj.  */
#define BASE(NAME) \
  namespace bases { const function_base *const NAME = &NAME##_obj; }

/* XXTVarith */
BASE (xt_vgmulxor)
BASE (xt_vilo)
BASE (xt_vile)
BASE (xt_vcrcfoldr)
BASE (xt_vcrcfoldn)
/* XXTVcoder  */
BASE (xt_vabd)
BASE (xt_vabdu)
BASE (xt_vaba)
BASE (xt_vabau)
BASE (xt_vabsmax)
BASE (xt_vfabd)
BASE (xt_vfabd_frm)
BASE (xt_vwabd)
BASE (xt_vwabdu)
BASE (xt_vwaba)
BASE (xt_vwabau)
} // end namespace riscv_vector
