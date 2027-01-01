;; Machine description for XuanTie vector extensions.
;; Copyright (C) 2026-2027 Free Software Foundation, Inc.
;; Contributed by Alibaba DAMO Academy XuanTie Team.

;; This file is part of GCC.

;; GCC is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3, or (at your option)
;; any later version.

;; GCC is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with GCC; see the file COPYING3.  If not see
;; <http://www.gnu.org/licenses/>.

(define_c_enum "unspec" [
  ; XXTVarith
  UNSPEC_XT_VGMULXOR
  UNSPEC_XT_VILO
  UNSPEC_XT_VILE
  UNSPEC_XT_VCRCFOLDR
  UNSPEC_XT_VCRCFOLDN

  ; XXTVcoder
  UNSPEC_XT_VABD
  UNSPEC_XT_VABDU
  UNSPEC_XT_VABA
  UNSPEC_XT_VABAU
  UNSPEC_XT_VFABD
  UNSPEC_XT_VWABD
  UNSPEC_XT_VWABDU
  UNSPEC_XT_VWABA
  UNSPEC_XT_VWABAU
  UNSPEC_XT_VABSMAX

])

;; XXTVarith
(define_int_iterator UNSPEC_XT_VGMULXOR_IT [
  UNSPEC_XT_VGMULXOR
])

(define_int_iterator UNSPEC_XT_VIL_IT [
  UNSPEC_XT_VILO
  UNSPEC_XT_VILE
])

(define_int_iterator UNSPEC_XT_VCRCFOLD_IT [
  UNSPEC_XT_VCRCFOLDR
  UNSPEC_XT_VCRCFOLDN
])

(define_int_attr xxtvarith_ins_name [
  (UNSPEC_XT_VGMULXOR "vgmulxor")
  (UNSPEC_XT_VILO "vilo") (UNSPEC_XT_VILE "vile")
  (UNSPEC_XT_VCRCFOLDR "vcrcfoldr") (UNSPEC_XT_VCRCFOLDN "vcrcfoldn")
])

(define_mode_iterator VI_Q [
  RVVM8QI RVVM4QI RVVM2QI RVVM1QI RVVMF2QI RVVMF4QI
  (RVVMF8QI "TARGET_MIN_VLEN > 32")
])

(define_insn "@xt_pred_<xxtvarith_ins_name><mode>"
  [(set (match_operand:VI_Q 0 "register_operand"    "=vr")
     (if_then_else:VI_Q
       (unspec:<VM>
	 [(match_operand 4 "vector_length_operand" " rK")
	  (match_operand 5 "const_int_operand"     "  i")
	  (match_operand 6 "const_int_operand"     "  i")
	  (reg:SI VL_REGNUM)
	  (reg:SI VTYPE_REGNUM)] UNSPEC_VPREDICATE)
       (unspec:VI_Q
	 [(match_operand:VI_Q 1 "register_operand" " 0")
	  (match_operand:VI_Q 2 "register_operand" "vr")
	  (match_operand:VI_Q 3 "register_operand" "vr")] UNSPEC_XT_VGMULXOR_IT)
       (match_dup 1)))]
  "TARGET_VECTOR && TARGET_XXTVARITH"
  "xt.<xxtvarith_ins_name>.vv\t%0,%2,%3"
  [(set_attr "type" "xt_vgmulxor")
   (set_attr "mode" "<MODE>")])

(define_insn "@xt_pred_<xxtvarith_ins_name><mode>"
  [(set (match_operand:V_VLS 0 "register_operand"	   "=vr, vr")
    (if_then_else:V_VLS
      (unspec:<VM>
	[(match_operand 4 "vector_length_operand"    " rK, rK")
	(match_operand 5 "const_int_operand"	" i,  i")
	(match_operand 6 "const_int_operand"	" i,  i")
	(reg:SI VL_REGNUM)
	(reg:SI VTYPE_REGNUM)] UNSPEC_VPREDICATE)
      (unspec:V_VLS
	[(match_operand:V_VLS 2 "register_operand" "vr,vr")
	 (match_operand:V_VLS 3 "register_operand" "vr,vr")] UNSPEC_XT_VIL_IT)
      (match_operand:V_VLS 1 "vector_merge_operand"     "vu,0")))]
  "TARGET_VECTOR && TARGET_XXTVARITH"
  "xt.<xxtvarith_ins_name>.vv\t%0,%2,%3"
  [(set_attr "type" "xt_<xxtvarith_ins_name>")
   (set_attr "mode" "<MODE>")])

(define_insn "@xt_pred_<xxtvarith_ins_name><mode>"
  [(set (match_operand:VI_D 0 "register_operand"     "=vr")
     (if_then_else:VI_D
       (unspec:<VM>
	 [(match_operand 4 "vector_length_operand"     "rK")
	  (match_operand 5 "const_int_operand"	 " i")
	  (match_operand 6 "const_int_operand"	 " i")
	  (reg:SI VL_REGNUM)
	  (reg:SI VTYPE_REGNUM)] UNSPEC_VPREDICATE)
       (unspec:VI_D
	  [(match_operand:VI_D 1 "register_operand" " 0")
	   (match_operand:VI_D 2 "register_operand" "vr")
	   (match_operand:VI_D 3 "register_operand" "vr")]
	  UNSPEC_XT_VCRCFOLD_IT)
       (match_dup 1)))]
  "TARGET_VECTOR && TARGET_XXTVARITH"
  "xt.<xxtvarith_ins_name>.vv\t%0,%2,%3"
  [(set_attr "type" "xt_vcrcfold")
   (set_attr "mode" "<MODE>")])

;; XXTVcoder
(define_int_iterator UNSPEC_XT_VCODER_VAB_IT [
  UNSPEC_XT_VABD
  UNSPEC_XT_VABDU
])

(define_int_iterator UNSPEC_XT_VCODER_VABA_IT [
  UNSPEC_XT_VABA
  UNSPEC_XT_VABAU
])

(define_int_iterator UNSPEC_XT_VCODER_VAB_S_IT[
  UNSPEC_XT_VABD
])

(define_int_iterator UNSPEC_XT_VCODER_VAB_U_IT[
  UNSPEC_XT_VABDU
])

(define_int_iterator UNSPEC_XT_VCODER_VABA_S_IT [
  UNSPEC_XT_VABA
])

(define_int_iterator UNSPEC_XT_VCODER_VABA_U_IT [
  UNSPEC_XT_VABAU
])

(define_int_iterator UNSPEC_XT_VCODER_VV_IT [
  UNSPEC_XT_VABSMAX
])

(define_int_iterator UNSPEC_XT_VCODER_VWAB_IT [
  UNSPEC_XT_VWABD
  UNSPEC_XT_VWABDU
])

(define_int_iterator UNSPEC_XT_VCODER_VWABA_IT [
  UNSPEC_XT_VWABA
  UNSPEC_XT_VWABAU
])

(define_int_attr xxtvcoder_imm_constraint [
  (UNSPEC_XT_VABD "P") (UNSPEC_XT_VABDU "K")
  (UNSPEC_XT_VABA "P") (UNSPEC_XT_VABAU "K")])

(define_int_attr xxtvcoder_insn [
  (UNSPEC_XT_VABD "vabd") (UNSPEC_XT_VABDU "vabdu")
  (UNSPEC_XT_VABA "vaba") (UNSPEC_XT_VABAU "vabau")
  (UNSPEC_XT_VWABD "vwabd") (UNSPEC_XT_VWABDU "vwabdu")
  (UNSPEC_XT_VWABA "vwaba") (UNSPEC_XT_VWABAU "vwabau")
  (UNSPEC_XT_VABSMAX "vabsmax")])

(define_insn "@xt_pred_vcoder_<xxtvcoder_insn><mode>"
  [(set (match_operand:V_VLSI 0 "register_operand"	"=vd, vd, vr, vr, vd, vd, vr, vr")
	(if_then_else:V_VLSI
	  (unspec:<VM>
	    [(match_operand:<VM> 1 "vector_mask_operand" " vm, vm,Wc1, Wc1, vm, vm,Wc1,Wc1")
	     (match_operand 5 "vector_length_operand"    "rvl,rvl,rvl, rvl,rvl,rvl,rvl,rvl")
	     (match_operand 6 "const_int_operand"	 "  i,  i,  i,   i,  i,  i,  i,  i")
	     (match_operand 7 "const_int_operand"	 "  i,  i,  i,   i,  i,  i,  i,  i")
	     (match_operand 8 "const_int_operand"	 "  i,  i,  i,   i,  i,  i,  i,  i")
	     (reg:SI VL_REGNUM)
	     (reg:SI VTYPE_REGNUM)] UNSPEC_VPREDICATE)
	  (unspec:V_VLSI
	    [(match_operand:V_VLSI 3 "register_operand" "vr,vr,vr,vr,vr,vr,vr,vr")
	     (match_operand:V_VLSI 4 "vector_arith_operand" "vr,vr,vr,vr,vi,vi,vi,vi")] UNSPEC_XT_VCODER_VAB_S_IT)
	  (match_operand:V_VLSI 2 "vector_merge_operand"     "vu,0,vu,0,vu,0,vu,0")))]
  "TARGET_VECTOR && TARGET_XXTVCODER"
  "xt.<xxtvcoder_insn>.v%o4\t%0,%3,%v4%p1"
  [(set_attr "type" "vialu")
   (set_attr "mode" "<MODE>")])

(define_insn "@xt_pred_vcoder_<xxtvcoder_insn><mode>"
  [(set (match_operand:V_VLSI 0 "register_operand"	"=vd, vd, vr, vr, vd, vd, vr, vr")
	(if_then_else:V_VLSI
	  (unspec:<VM>
	    [(match_operand:<VM> 1 "vector_mask_operand" " vm, vm,Wc1, Wc1, vm, vm,Wc1,Wc1")
	     (match_operand 5 "vector_length_operand"    "rvl,rvl,rvl, rvl,rvl,rvl,rvl,rvl")
	     (match_operand 6 "const_int_operand"	 "  i,  i,  i,   i,  i,  i,  i,  i")
	     (match_operand 7 "const_int_operand"	 "  i,  i,  i,   i,  i,  i,  i,  i")
	     (match_operand 8 "const_int_operand"	 "  i,  i,  i,   i,  i,  i,  i,  i")
	     (reg:SI VL_REGNUM)
	     (reg:SI VTYPE_REGNUM)] UNSPEC_VPREDICATE)
	  (unspec:V_VLSI
	    [(match_operand:V_VLSI 3 "register_operand" "vr,vr,vr,vr,vr,vr,vr,vr")
	     (match_operand:V_VLSI 4 "vector_shift_operand" "vr,vr,vr,vr,vk,vk,vk,vk")] UNSPEC_XT_VCODER_VAB_U_IT)
	  (match_operand:V_VLSI 2 "vector_merge_operand"     "vu,0,vu,0,vu,0,vu,0")))]
  "TARGET_VECTOR && TARGET_XXTVCODER"
  "xt.<xxtvcoder_insn>.v%o4\t%0,%3,%v4%p1"
  [(set_attr "type" "vialu")
   (set_attr "mode" "<MODE>")])

;; The accumulator is also the merge value, but it must be an explicit
;; input to the active operation even when every lane is active.
(define_insn "@xt_pred_vcoder_<xxtvcoder_insn><mode>"
  [(set (match_operand:V_VLSI 0 "register_operand" "=vd, vr, vd, vr")
	(if_then_else:V_VLSI
	  (unspec:<VM>
	    [(match_operand:<VM> 1 "vector_mask_operand" " vm,Wc1, vm,Wc1")
	     (match_operand 5 "vector_length_operand"   "rvl,rvl,rvl,rvl")
	     (match_operand 6 "const_int_operand"       "  i,  i,  i,  i")
	     (match_operand 7 "const_int_operand"       "  i,  i,  i,  i")
	     (match_operand 8 "const_int_operand"       "  i,  i,  i,  i")
	     (reg:SI VL_REGNUM)
	     (reg:SI VTYPE_REGNUM)] UNSPEC_VPREDICATE)
	  (unspec:V_VLSI
	    [(match_operand:V_VLSI 3 "register_operand"     "vr,vr,vr,vr")
	     (match_operand:V_VLSI 4 "vector_arith_operand" "vr,vr,vi,vi")
	     (match_operand:V_VLSI 2 "register_operand"     " 0, 0, 0, 0")]
	    UNSPEC_XT_VCODER_VABA_S_IT)
	  (match_dup 2)))]
  "TARGET_VECTOR && TARGET_XXTVCODER"
  "xt.<xxtvcoder_insn>.v%o4\t%0,%3,%v4%p1"
  [(set_attr "type" "vialu")
   (set_attr "mode" "<MODE>")])

(define_insn "@xt_pred_vcoder_<xxtvcoder_insn><mode>"
  [(set (match_operand:V_VLSI 0 "register_operand" "=vd, vr, vd, vr")
	(if_then_else:V_VLSI
	  (unspec:<VM>
	    [(match_operand:<VM> 1 "vector_mask_operand" " vm,Wc1, vm,Wc1")
	     (match_operand 5 "vector_length_operand"   "rvl,rvl,rvl,rvl")
	     (match_operand 6 "const_int_operand"       "  i,  i,  i,  i")
	     (match_operand 7 "const_int_operand"       "  i,  i,  i,  i")
	     (match_operand 8 "const_int_operand"       "  i,  i,  i,  i")
	     (reg:SI VL_REGNUM)
	     (reg:SI VTYPE_REGNUM)] UNSPEC_VPREDICATE)
	  (unspec:V_VLSI
	    [(match_operand:V_VLSI 3 "register_operand"     "vr,vr,vr,vr")
	     (match_operand:V_VLSI 4 "vector_shift_operand" "vr,vr,vk,vk")
	     (match_operand:V_VLSI 2 "register_operand"     " 0, 0, 0, 0")]
	    UNSPEC_XT_VCODER_VABA_U_IT)
	  (match_dup 2)))]
  "TARGET_VECTOR && TARGET_XXTVCODER"
  "xt.<xxtvcoder_insn>.v%o4\t%0,%3,%v4%p1"
  [(set_attr "type" "vialu")
   (set_attr "mode" "<MODE>")])

(define_insn "@xt_pred_vcoder_float<mode>"
  [(set (match_operand:V_VLSF 0 "register_operand"	   "=vd, vd, vr, vr")
	(if_then_else:V_VLSF
	  (unspec:<VM>
	    [(match_operand:<VM> 1 "vector_mask_operand" " vm, vm,Wc1,Wc1")
	     (match_operand 5 "vector_length_operand"    "rvl,rvl,rvl,rvl")
	     (match_operand 6 "const_int_operand"	"  i,  i,  i,  i")
	     (match_operand 7 "const_int_operand"	"  i,  i,  i,  i")
	     (match_operand 8 "const_int_operand"	"  i,  i,  i,  i")
	     (match_operand 9 "const_int_operand"	"  i,  i,  i,  i")
	     (reg:SI VL_REGNUM)
	     (reg:SI VTYPE_REGNUM)
	     (reg:SI FRM_REGNUM)] UNSPEC_VPREDICATE)
	  (unspec:V_VLSF
	    [(match_operand:V_VLSF 3 "register_operand"       " vr, vr, vr, vr")
	     (match_operand:V_VLSF 4 "register_operand"       " vr, vr, vr, vr")] UNSPEC_XT_VFABD)
	  (match_operand:V_VLSF 2 "vector_merge_operand"     " vu,  0, vu,  0")))]
  "TARGET_VECTOR && TARGET_XXTVCODER"
  "xt.vfabd.vv\t%0,%3,%4%p1"
  [(set_attr "type" "vfalu")
   (set_attr "mode" "<MODE>")
   (set (attr "frm_mode")
	(symbol_ref "riscv_vector::get_frm_mode (operands[9])"))])

(define_insn "@xt_pred_vcoder_<xxtvcoder_insn><mode>"
  [(set (match_operand:V_VLSI 0 "register_operand"      "=vd, vd, vr, vr")
	(if_then_else:V_VLSI
	  (unspec:<VM>
	    [(match_operand:<VM> 1 "vector_mask_operand" " vm, vm,Wc1,Wc1")
	     (match_operand 5 "vector_length_operand"    "rvl,rvl,rvl,rvl")
	     (match_operand 6 "const_int_operand"	"  i,  i,  i,  i")
	     (match_operand 7 "const_int_operand"	"  i,  i,  i,  i")
	     (match_operand 8 "const_int_operand"	"  i,  i,  i,  i")
	     (reg:SI VL_REGNUM)
	     (reg:SI VTYPE_REGNUM)] UNSPEC_VPREDICATE)
	  (unspec:V_VLSI
	    [(match_operand:V_VLSI 3 "register_operand"  " vr, vr, vr, vr")
	     (match_operand:V_VLSI 4 "register_operand"  " vr, vr, vr, vr")]
	    UNSPEC_XT_VCODER_VV_IT)
	  (match_operand:V_VLSI 2 "vector_merge_operand" " vu,  0, vu,  0")))]
  "TARGET_VECTOR && TARGET_XXTVCODER"
  "xt.<xxtvcoder_insn>.vv\t%0,%3,%4%p1"
  [(set_attr "type" "vialu")
   (set_attr "mode" "<MODE>")])

(define_insn "@xt_pred_vcoder_<xxtvcoder_insn><mode>_scalar"
  [(set (match_operand:V_VLSI_QHS 0 "register_operand" "=vd,vd, vr, vr")
	(if_then_else:V_VLSI_QHS
	  (unspec:<VM>
	    [(match_operand:<VM> 1 "vector_mask_operand" "vm,vm,Wc1,Wc1")
	     (match_operand 5 "vector_length_operand"  "rvl,rvl,rvl,rvl")
	     (match_operand 6 "const_int_operand"	" i, i,  i,  i")
	     (match_operand 7 "const_int_operand"	" i, i,  i,  i")
	     (match_operand 8 "const_int_operand"	" i, i,  i,  i")
	     (reg:SI VL_REGNUM)
	     (reg:SI VTYPE_REGNUM)] UNSPEC_VPREDICATE)
	  (unspec:V_VLSI_QHS
	    [(match_operand:V_VLSI_QHS 3 "register_operand" "vr,vr,vr,vr")
	     (vec_duplicate:V_VLSI_QHS
	       (match_operand:<VEL> 4 "reg_or_0_operand"  "rJ,rJ, rJ, rJ"))] UNSPEC_XT_VCODER_VAB_IT)
	  (match_operand:V_VLSI_QHS 2 "vector_merge_operand" "vu,0,vu,0")))]
  "TARGET_VECTOR && TARGET_XXTVCODER"
  "xt.<xxtvcoder_insn>.vx\t%0,%3,%z4%p1"
  [(set_attr "type" "vialu")
   (set_attr "mode" "<MODE>")])

(define_insn "@xt_pred_vcoder_<xxtvcoder_insn><mode>_scalar"
  [(set (match_operand:V_VLSI_QHS 0 "register_operand" "=vd, vr")
	(if_then_else:V_VLSI_QHS
	  (unspec:<VM>
	    [(match_operand:<VM> 1 "vector_mask_operand" " vm,Wc1")
	     (match_operand 5 "vector_length_operand"   "rvl,rvl")
	     (match_operand 6 "const_int_operand"       "  i,  i")
	     (match_operand 7 "const_int_operand"       "  i,  i")
	     (match_operand 8 "const_int_operand"       "  i,  i")
	     (reg:SI VL_REGNUM)
	     (reg:SI VTYPE_REGNUM)] UNSPEC_VPREDICATE)
	  (unspec:V_VLSI_QHS
	    [(match_operand:V_VLSI_QHS 3 "register_operand" "vr,vr")
	     (vec_duplicate:V_VLSI_QHS
	       (match_operand:<VEL> 4 "reg_or_0_operand" "rJ,rJ"))
	     (match_operand:V_VLSI_QHS 2 "register_operand" "0,0")]
	    UNSPEC_XT_VCODER_VABA_IT)
	  (match_dup 2)))]
  "TARGET_VECTOR && TARGET_XXTVCODER"
  "xt.<xxtvcoder_insn>.vx\t%0,%3,%z4%p1"
  [(set_attr "type" "vialu")
   (set_attr "mode" "<MODE>")])

;; A SEW64 scalar need not fit in an RV32 general-purpose register.
;; Broadcast the complete value and use the vector form when necessary.
(define_expand "@xt_pred_vcoder_<xxtvcoder_insn><mode>_scalar"
  [(set (match_operand:V_VLSI_D 0 "register_operand")
	(if_then_else:V_VLSI_D
	  (unspec:<VM>
	    [(match_operand:<VM> 1 "vector_mask_operand")
	     (match_operand 5 "vector_length_operand")
	     (match_operand 6 "const_int_operand")
	     (match_operand 7 "const_int_operand")
	     (match_operand 8 "const_int_operand")
	     (reg:SI VL_REGNUM)
	     (reg:SI VTYPE_REGNUM)] UNSPEC_VPREDICATE)
	  (unspec:V_VLSI_D
	    [(match_operand:V_VLSI_D 3 "register_operand")
	     (vec_duplicate:V_VLSI_D
	       (match_operand:<VEL> 4 "reg_or_int_operand"))]
	    UNSPEC_XT_VCODER_VAB_IT)
	  (match_operand:V_VLSI_D 2 "vector_merge_operand")))]
  "TARGET_VECTOR && TARGET_XXTVCODER"
{
  if (riscv_vector::sew64_scalar_helper (
	operands, &operands[4], operands[5], <MODE>mode,
	satisfies_constraint_<xxtvcoder_imm_constraint> (operands[4]),
	[] (rtx *operands, rtx broadcast_scalar) {
	  emit_insn (gen_xt_pred_vcoder_<xxtvcoder_insn><mode> (
	    operands[0], operands[1], operands[2], operands[3],
	    broadcast_scalar, operands[5], operands[6], operands[7],
	    operands[8]));
	}, (riscv_vector::avl_type) INTVAL (operands[8])))
    DONE;
})

(define_expand "@xt_pred_vcoder_<xxtvcoder_insn><mode>_scalar"
  [(set (match_operand:V_VLSI_D 0 "register_operand")
	(if_then_else:V_VLSI_D
	  (unspec:<VM>
	    [(match_operand:<VM> 1 "vector_mask_operand")
	     (match_operand 5 "vector_length_operand")
	     (match_operand 6 "const_int_operand")
	     (match_operand 7 "const_int_operand")
	     (match_operand 8 "const_int_operand")
	     (reg:SI VL_REGNUM)
	     (reg:SI VTYPE_REGNUM)] UNSPEC_VPREDICATE)
	  (unspec:V_VLSI_D
	    [(match_operand:V_VLSI_D 3 "register_operand")
	     (vec_duplicate:V_VLSI_D
	       (match_operand:<VEL> 4 "reg_or_int_operand"))
	     (match_operand:V_VLSI_D 2 "register_operand")]
	    UNSPEC_XT_VCODER_VABA_IT)
	  (match_dup 2)))]
  "TARGET_VECTOR && TARGET_XXTVCODER"
{
  if (riscv_vector::sew64_scalar_helper (
	operands, &operands[4], operands[5], <MODE>mode,
	satisfies_constraint_<xxtvcoder_imm_constraint> (operands[4]),
	[] (rtx *operands, rtx broadcast_scalar) {
	  emit_insn (gen_xt_pred_vcoder_<xxtvcoder_insn><mode> (
	    operands[0], operands[1], operands[2], operands[3],
	    broadcast_scalar, operands[5], operands[6], operands[7],
	    operands[8]));
	}, (riscv_vector::avl_type) INTVAL (operands[8])))
    DONE;
})

(define_insn "*xt_pred_vcoder_<xxtvcoder_insn><mode>_scalar"
  [(set (match_operand:V_VLSI_D 0 "register_operand" "=vd,vd, vr, vr")
	(if_then_else:V_VLSI_D
	  (unspec:<VM>
	    [(match_operand:<VM> 1 "vector_mask_operand" " vm, vm,Wc1,Wc1")
	     (match_operand 5 "vector_length_operand"   "rvl,rvl,rvl,rvl")
	     (match_operand 6 "const_int_operand"       "  i,  i,  i,  i")
	     (match_operand 7 "const_int_operand"       "  i,  i,  i,  i")
	     (match_operand 8 "const_int_operand"       "  i,  i,  i,  i")
	     (reg:SI VL_REGNUM)
	     (reg:SI VTYPE_REGNUM)] UNSPEC_VPREDICATE)
	  (unspec:V_VLSI_D
	    [(match_operand:V_VLSI_D 3 "register_operand" "vr,vr,vr,vr")
	     (vec_duplicate:V_VLSI_D
	       (match_operand:<VEL> 4 "reg_or_0_operand" "rJ,rJ,rJ,rJ"))]
	    UNSPEC_XT_VCODER_VAB_IT)
	  (match_operand:V_VLSI_D 2 "vector_merge_operand" "vu,0,vu,0")))]
  "TARGET_VECTOR && TARGET_XXTVCODER"
  "xt.<xxtvcoder_insn>.vx\t%0,%3,%z4%p1"
  [(set_attr "type" "vialu")
   (set_attr "mode" "<MODE>")])

(define_insn "*xt_pred_vcoder_<xxtvcoder_insn><mode>_scalar"
  [(set (match_operand:V_VLSI_D 0 "register_operand" "=vd, vr")
	(if_then_else:V_VLSI_D
	  (unspec:<VM>
	    [(match_operand:<VM> 1 "vector_mask_operand" " vm,Wc1")
	     (match_operand 5 "vector_length_operand"   "rvl,rvl")
	     (match_operand 6 "const_int_operand"       "  i,  i")
	     (match_operand 7 "const_int_operand"       "  i,  i")
	     (match_operand 8 "const_int_operand"       "  i,  i")
	     (reg:SI VL_REGNUM)
	     (reg:SI VTYPE_REGNUM)] UNSPEC_VPREDICATE)
	  (unspec:V_VLSI_D
	    [(match_operand:V_VLSI_D 3 "register_operand" "vr,vr")
	     (vec_duplicate:V_VLSI_D
	       (match_operand:<VEL> 4 "reg_or_0_operand" "rJ,rJ"))
	     (match_operand:V_VLSI_D 2 "register_operand" "0,0")]
	    UNSPEC_XT_VCODER_VABA_IT)
	  (match_dup 2)))]
  "TARGET_VECTOR && TARGET_XXTVCODER"
  "xt.<xxtvcoder_insn>.vx\t%0,%3,%z4%p1"
  [(set_attr "type" "vialu")
   (set_attr "mode" "<MODE>")])

(define_insn "*xt_pred_vcoder_<xxtvcoder_insn><mode>_extended_scalar"
  [(set (match_operand:V_VLSI_D 0 "register_operand" "=vd,vd, vr, vr")
	(if_then_else:V_VLSI_D
	  (unspec:<VM>
	    [(match_operand:<VM> 1 "vector_mask_operand" " vm, vm,Wc1,Wc1")
	     (match_operand 5 "vector_length_operand"   "rvl,rvl,rvl,rvl")
	     (match_operand 6 "const_int_operand"       "  i,  i,  i,  i")
	     (match_operand 7 "const_int_operand"       "  i,  i,  i,  i")
	     (match_operand 8 "const_int_operand"       "  i,  i,  i,  i")
	     (reg:SI VL_REGNUM)
	     (reg:SI VTYPE_REGNUM)] UNSPEC_VPREDICATE)
	  (unspec:V_VLSI_D
	    [(match_operand:V_VLSI_D 3 "register_operand" "vr,vr,vr,vr")
	     (vec_duplicate:V_VLSI_D
	       (sign_extend:<VEL>
		 (match_operand:<VSUBEL> 4 "reg_or_0_operand" "rJ,rJ,rJ,rJ")))]
	    UNSPEC_XT_VCODER_VAB_IT)
	  (match_operand:V_VLSI_D 2 "vector_merge_operand" "vu,0,vu,0")))]
  "TARGET_VECTOR && TARGET_XXTVCODER && !TARGET_64BIT"
  "xt.<xxtvcoder_insn>.vx\t%0,%3,%z4%p1"
  [(set_attr "type" "vialu")
   (set_attr "mode" "<MODE>")])

(define_insn "*xt_pred_vcoder_<xxtvcoder_insn><mode>_extended_scalar"
  [(set (match_operand:V_VLSI_D 0 "register_operand" "=vd, vr")
	(if_then_else:V_VLSI_D
	  (unspec:<VM>
	    [(match_operand:<VM> 1 "vector_mask_operand" " vm,Wc1")
	     (match_operand 5 "vector_length_operand"   "rvl,rvl")
	     (match_operand 6 "const_int_operand"       "  i,  i")
	     (match_operand 7 "const_int_operand"       "  i,  i")
	     (match_operand 8 "const_int_operand"       "  i,  i")
	     (reg:SI VL_REGNUM)
	     (reg:SI VTYPE_REGNUM)] UNSPEC_VPREDICATE)
	  (unspec:V_VLSI_D
	    [(match_operand:V_VLSI_D 3 "register_operand" "vr,vr")
	     (vec_duplicate:V_VLSI_D
	       (sign_extend:<VEL>
		 (match_operand:<VSUBEL> 4 "reg_or_0_operand" "rJ,rJ")))
	     (match_operand:V_VLSI_D 2 "register_operand" "0,0")]
	    UNSPEC_XT_VCODER_VABA_IT)
	  (match_dup 2)))]
  "TARGET_VECTOR && TARGET_XXTVCODER && !TARGET_64BIT"
  "xt.<xxtvcoder_insn>.vx\t%0,%3,%z4%p1"
  [(set_attr "type" "vialu")
   (set_attr "mode" "<MODE>")])

(define_insn "@xt_pred_vcoder_float<mode>_scalar"
  [(set (match_operand:VF 0 "register_operand"	   "=vd, vd, vr, vr")
	(if_then_else:VF
	  (unspec:<VM>
	    [(match_operand:<VM> 1 "vector_mask_operand" " vm, vm,Wc1,Wc1")
	     (match_operand 5 "vector_length_operand"    "rvl,rvl,rvl,rvl")
	     (match_operand 6 "const_int_operand"	"  i,  i,  i,  i")
	     (match_operand 7 "const_int_operand"	"  i,  i,  i,  i")
	     (match_operand 8 "const_int_operand"	"  i,  i,  i,  i")
	     (match_operand 9 "const_int_operand"	"  i,  i,  i,  i")
	     (reg:SI VL_REGNUM)
	     (reg:SI VTYPE_REGNUM)
	     (reg:SI FRM_REGNUM)] UNSPEC_VPREDICATE)
	  (unspec:VF
	    [(match_operand:VF 3 "register_operand"       " vr, vr, vr, vr")
	     (vec_duplicate:VF
	       (match_operand:<VEL> 4 "register_operand"  "  f,  f,  f,  f"))] UNSPEC_XT_VFABD)
	  (match_operand:VF 2 "vector_merge_operand"     " vu,  0, vu,  0")))]
  "TARGET_VECTOR && TARGET_XXTVCODER"
  "xt.vfabd.vf\t%0,%3,%4%p1"
  [(set_attr "type" "vfalu")
   (set_attr "mode" "<MODE>")
   (set (attr "frm_mode")
	(symbol_ref "riscv_vector::get_frm_mode (operands[9])"))])

(define_insn "@xt_pred_vcoder_<xxtvcoder_insn><mode>"
  [(set (match_operand:VWEXTI 0 "register_operand"	   "=vd, vd, vr, vr")
	(if_then_else:VWEXTI
	  (unspec:<VM>
	    [(match_operand:<VM> 1 "vector_mask_operand" " vm, vm,Wc1,Wc1")
	     (match_operand 5 "vector_length_operand"    "rvl,rvl,rvl,rvl")
	     (match_operand 6 "const_int_operand"	"  i,  i,  i,  i")
	     (match_operand 7 "const_int_operand"	"  i,  i,  i,  i")
	     (match_operand 8 "const_int_operand"	"  i,  i,  i,  i")
	     (reg:SI VL_REGNUM)
	     (reg:SI VTYPE_REGNUM)] UNSPEC_VPREDICATE)
	  (unspec:VWEXTI
	    [(match_operand:<V_DOUBLE_TRUNC> 3 "register_operand"       "Wvr,Wvr,Wvr,Wvr")
	     (match_operand:<V_DOUBLE_TRUNC> 4 "register_operand"       "Wvr,Wvr,Wvr,Wvr")] UNSPEC_XT_VCODER_VWAB_IT)
	  (match_operand:VWEXTI 2 "vector_merge_operand"     " vu,  0, vu,  0")))]
  "TARGET_VECTOR && TARGET_XXTVCODER"
  "xt.<xxtvcoder_insn>.vv\t%0,%3,%4%p1"
  [(set_attr "type" "viwalu")
   (set_attr "mode" "<V_DOUBLE_TRUNC>")
   (set_attr "vl_op_idx" "5")
   (set (attr "ta") (symbol_ref "riscv_vector::get_ta(operands[6])"))
   (set (attr "ma") (symbol_ref "riscv_vector::get_ma(operands[7])"))
   (set (attr "avl_type_idx") (const_int 8))])

(define_insn "@xt_pred_vcoder_<xxtvcoder_insn><mode>_scalar"
  [(set (match_operand:VWEXTI 0 "register_operand"	   "=vd, vd, vr, vr")
	(if_then_else:VWEXTI
	  (unspec:<VM>
	    [(match_operand:<VM> 1 "vector_mask_operand" " vm, vm,Wc1,Wc1")
	     (match_operand 5 "vector_length_operand"    "rvl,rvl,rvl,rvl")
	     (match_operand 6 "const_int_operand"	"  i,  i,  i,  i")
	     (match_operand 7 "const_int_operand"	"  i,  i,  i,  i")
	     (match_operand 8 "const_int_operand"	"  i,  i,  i,  i")
	     (reg:SI VL_REGNUM)
	     (reg:SI VTYPE_REGNUM)] UNSPEC_VPREDICATE)
	  (unspec:VWEXTI
	    [(match_operand:<V_DOUBLE_TRUNC> 3 "register_operand"       "Wvr,Wvr,Wvr,Wvr")
	     (match_operand:<VSUBEL> 4 "register_operand"       " r, r, r, r")] UNSPEC_XT_VCODER_VWAB_IT)
	  (match_operand:VWEXTI 2 "vector_merge_operand"     " vu,  0, vu,  0")))]
  "TARGET_VECTOR && TARGET_XXTVCODER"
  "xt.<xxtvcoder_insn>.vx\t%0,%3,%4%p1"
  [(set_attr "type" "viwalu")
   (set_attr "mode" "<V_DOUBLE_TRUNC>")
   (set_attr "vl_op_idx" "5")
   (set (attr "ta") (symbol_ref "riscv_vector::get_ta(operands[6])"))
   (set (attr "ma") (symbol_ref "riscv_vector::get_ma(operands[7])"))
   (set (attr "avl_type_idx") (const_int 8))])

;; Keep the widening destination disjoint from both narrow vector inputs.
(define_insn "@xt_pred_vcoder_<xxtvcoder_insn><mode>"
  [(set (match_operand:VWEXTI 0 "register_operand" "=&vd,&vr")
	(if_then_else:VWEXTI
	  (unspec:<VM>
	    [(match_operand:<VM> 1 "vector_mask_operand" " vm,Wc1")
	     (match_operand 5 "vector_length_operand"   "rvl,rvl")
	     (match_operand 6 "const_int_operand"       "  i,  i")
	     (match_operand 7 "const_int_operand"       "  i,  i")
	     (match_operand 8 "const_int_operand"       "  i,  i")
	     (reg:SI VL_REGNUM)
	     (reg:SI VTYPE_REGNUM)] UNSPEC_VPREDICATE)
	  (unspec:VWEXTI
	    [(match_operand:<V_DOUBLE_TRUNC> 3 "register_operand" "vr,vr")
	     (match_operand:<V_DOUBLE_TRUNC> 4 "register_operand" "vr,vr")
	     (match_operand:VWEXTI 2 "register_operand" "0,0")]
	    UNSPEC_XT_VCODER_VWABA_IT)
	  (match_dup 2)))]
  "TARGET_VECTOR && TARGET_XXTVCODER"
  "xt.<xxtvcoder_insn>.vv\t%0,%3,%4%p1"
  [(set_attr "type" "viwalu")
   (set_attr "mode" "<V_DOUBLE_TRUNC>")
   (set_attr "vl_op_idx" "5")
   (set (attr "ta") (symbol_ref "riscv_vector::get_ta (operands[6])"))
   (set (attr "ma") (symbol_ref "riscv_vector::get_ma (operands[7])"))
   (set (attr "avl_type_idx") (const_int 8))])

(define_insn "@xt_pred_vcoder_<xxtvcoder_insn><mode>_scalar"
  [(set (match_operand:VWEXTI 0 "register_operand" "=&vd,&vr")
	(if_then_else:VWEXTI
	  (unspec:<VM>
	    [(match_operand:<VM> 1 "vector_mask_operand" " vm,Wc1")
	     (match_operand 5 "vector_length_operand"   "rvl,rvl")
	     (match_operand 6 "const_int_operand"       "  i,  i")
	     (match_operand 7 "const_int_operand"       "  i,  i")
	     (match_operand 8 "const_int_operand"       "  i,  i")
	     (reg:SI VL_REGNUM)
	     (reg:SI VTYPE_REGNUM)] UNSPEC_VPREDICATE)
	  (unspec:VWEXTI
	    [(match_operand:<V_DOUBLE_TRUNC> 3 "register_operand" "vr,vr")
	     (match_operand:<VSUBEL> 4 "register_operand" "r,r")
	     (match_operand:VWEXTI 2 "register_operand" "0,0")]
	    UNSPEC_XT_VCODER_VWABA_IT)
	  (match_dup 2)))]
  "TARGET_VECTOR && TARGET_XXTVCODER"
  "xt.<xxtvcoder_insn>.vx\t%0,%3,%4%p1"
  [(set_attr "type" "viwalu")
   (set_attr "mode" "<V_DOUBLE_TRUNC>")
   (set_attr "vl_op_idx" "5")
   (set (attr "ta") (symbol_ref "riscv_vector::get_ta (operands[6])"))
   (set (attr "ma") (symbol_ref "riscv_vector::get_ma (operands[7])"))
   (set (attr "avl_type_idx") (const_int 8))])
