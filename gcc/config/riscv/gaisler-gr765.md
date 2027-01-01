;; Gaisler GR765 DFA-based pipeline description.
;; Copyright (C) 2026-2027 Free Software Foundation, Inc.

;; This file is part of GCC.

;; GCC is free software; you can redistribute it and/or modify it
;; under the terms of the GNU General Public License as published
;; by the Free Software Foundation; either version 3, or (at your
;; option) any later version.

;; GCC is distributed in the hope that it will be useful, but WITHOUT
;; ANY WARRANTY; without even the implied warranty of MERCHANTABILITY
;; or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU General Public
;; License for more details.

;; You should have received a copy of the GNU General Public License
;; along with GCC; see the file COPYING3.  If not see
;; <http://www.gnu.org/licenses/>.


(define_automaton "gaisler_gr765")
(define_cpu_unit "gaisler_gr765_lane0" "gaisler_gr765")
(define_cpu_unit "gaisler_gr765_lane1" "gaisler_gr765")
(define_cpu_unit "gaisler_gr765_mul" "gaisler_gr765")
(define_cpu_unit "gaisler_gr765_crypto" "gaisler_gr765")
(define_cpu_unit "gaisler_gr765_store_block" "gaisler_gr765")
(define_cpu_unit "gaisler_gr765_store_small" "gaisler_gr765")
(define_cpu_unit "gaisler_gr765_fdivsqrt" "gaisler_gr765")

(define_reservation "gaisler_gr765_dual_issue"
  "gaisler_gr765_lane0|gaisler_gr765_lane1")
(define_reservation "gaisler_gr765_single_issue"
  "gaisler_gr765_lane0+gaisler_gr765_lane1")

(define_insn_reservation "gaisler_gr765_alu" 1
  (and (eq_attr "tune" "gaisler_gr765")
       (eq_attr "type" "unknown,const,arith,shift,slt,multi,auipc,nop,logical,\
			move,bitmanip,min,max,minu,maxu,clz,ctz,rotate,\
			condmove,mvpair,zicond,cpop"))
  "gaisler_gr765_dual_issue")

(define_insn_reservation "gaisler_gr765_div" 35
  (and (eq_attr "tune" "gaisler_gr765")
       (eq_attr "type" "idiv"))
  "gaisler_gr765_single_issue")

(define_insn_reservation "gaisler_gr765_clmul" 1
  (and (eq_attr "tune" "gaisler_gr765")
       (eq_attr "type" "clmul"))
  "gaisler_gr765_single_issue")

(define_insn_reservation "gaisler_gr765_imul" 2
  (and (eq_attr "tune" "gaisler_gr765")
       (eq_attr "type" "imul"))
  "gaisler_gr765_dual_issue + gaisler_gr765_mul")

;; Only one load or store in a pair.
;; Avoid load in a pair directly after a pair that does a store.

(define_insn_reservation "gaisler_gr765_load" 2
  (and (eq_attr "tune" "gaisler_gr765")
       (eq_attr "type" "load,atomic"))
  "gaisler_gr765_lane0 + gaisler_gr765_store_block")

;; Avoid stores of smaller than 32 bit data in successive pairs.

(define_insn_reservation "gaisler_gr765_store_narrow" 1
  (and (eq_attr "tune" "gaisler_gr765")
       (and (eq_attr "type" "store")
	    (eq_attr "mode" "QI,HI")))
  "gaisler_gr765_lane0 + gaisler_gr765_store_block + gaisler_gr765_store_small,
   gaisler_gr765_store_block + gaisler_gr765_store_small")

(define_insn_reservation "gaisler_gr765_store" 1
  (and (eq_attr "tune" "gaisler_gr765")
       (and (eq_attr "type" "store")
	    (not (eq_attr "mode" "QI,HI"))))
  "gaisler_gr765_lane0 + gaisler_gr765_store_small, gaisler_gr765_store_block")

;; Only one branch or jump in a pair.

(define_insn_reservation "gaisler_gr765_branch" 1
  (and (eq_attr "tune" "gaisler_gr765")
       (eq_attr "type" "branch,sfb_alu"))
  "gaisler_gr765_lane1")

(define_insn_reservation "gaisler_gr765_jump" 1
  (and (eq_attr "tune" "gaisler_gr765")
       (eq_attr "type" "jump,call,jalr,ret,trap"))
  "gaisler_gr765_lane1")

(define_insn_reservation "gaisler_gr765_fmisc" 3
  (and (eq_attr "tune" "gaisler_gr765")
       (eq_attr "type" "fmove,fminmax"))
  "gaisler_gr765_single_issue")

(define_insn_reservation "gaisler_gr765_fmul" 4
  (and (eq_attr "tune" "gaisler_gr765")
       (eq_attr "type" "fmul,fcvt"))
  "gaisler_gr765_single_issue")

(define_insn_reservation "gaisler_gr765_mtc" 2
  (and (eq_attr "tune" "gaisler_gr765")
       (eq_attr "type" "mtc"))
  "gaisler_gr765_single_issue")

(define_insn_reservation "gaisler_gr765_i2f" 4
  (and (eq_attr "tune" "gaisler_gr765")
       (eq_attr "type" "fcvt_i2f"))
  "gaisler_gr765_single_issue")

(define_insn_reservation "gaisler_gr765_f2i" 4
  (and (eq_attr "tune" "gaisler_gr765")
       (eq_attr "type" "fcvt_f2i,fcmp"))
  "gaisler_gr765_single_issue*4")

(define_insn_reservation "gaisler_gr765_mfc" 2
  (and (eq_attr "tune" "gaisler_gr765")
       (eq_attr "type" "mfc"))
  "gaisler_gr765_single_issue*2")

(define_insn_reservation "gaisler_gr765_fadd" 5
  (and (eq_attr "tune" "gaisler_gr765")
       (eq_attr "type" "fadd,fmadd"))
  "gaisler_gr765_single_issue")

(define_insn_reservation "gaisler_gr765_fpload" 2
  (and (eq_attr "tune" "gaisler_gr765")
       (eq_attr "type" "fpload"))
  "gaisler_gr765_single_issue + gaisler_gr765_store_block")

(define_insn_reservation "gaisler_gr765_fpstore" 1
  (and (eq_attr "tune" "gaisler_gr765")
       (eq_attr "type" "fpstore"))
  "gaisler_gr765_single_issue + gaisler_gr765_store_small,
   gaisler_gr765_single_issue + gaisler_gr765_store_block")

(define_insn_reservation "gaisler_gr765_fdiv_s" 17
  (and (eq_attr "tune" "gaisler_gr765")
       (and (eq_attr "type" "fdiv")
	    (eq_attr "mode" "HF,SF")))
  "gaisler_gr765_single_issue + gaisler_gr765_fdivsqrt*15")

(define_insn_reservation "gaisler_gr765_fdiv_d" 20
  (and (eq_attr "tune" "gaisler_gr765")
       (and (eq_attr "type" "fdiv")
	    (not (eq_attr "mode" "HF,SF"))))
  "gaisler_gr765_single_issue + gaisler_gr765_fdivsqrt*18")

(define_insn_reservation "gaisler_gr765_fsqrt_s" 25
  (and (eq_attr "tune" "gaisler_gr765")
       (and (eq_attr "type" "fsqrt")
	    (eq_attr "mode" "HF,SF")))
  "gaisler_gr765_single_issue + gaisler_gr765_fdivsqrt*23")

(define_insn_reservation "gaisler_gr765_fsqrt_d" 28
  (and (eq_attr "tune" "gaisler_gr765")
       (and (eq_attr "type" "fsqrt")
	    (not (eq_attr "mode" "HF,SF"))))
  "gaisler_gr765_single_issue + gaisler_gr765_fdivsqrt*26")

;; Crypto instructions cannot issue together

(define_insn_reservation "gaisler_gr765_crypto" 1
  (and (eq_attr "tune" "gaisler_gr765")
       (eq_attr "type" "crypto"))
  "gaisler_gr765_dual_issue + gaisler_gr765_crypto")

(define_insn_reservation "gaisler_gr765_other" 1
  (and (eq_attr "tune" "gaisler_gr765")
       (eq_attr "type" "rdvlenb,rdvl,wrvxrm,wrfrm,
   rdfrm,vsetvl,vsetvl_pre,vlde,vste,vldm,vstm,vlds,vsts,
   vldux,vldox,vstux,vstox,vldff,vldr,vstr,
   vlsegde,vssegte,vlsegds,vssegts,vlsegdux,vlsegdox,vssegtux,vssegtox,vlsegdff,
   vialu,viwalu,vext,vicalu,vshift,vnshift,vicmp,viminmax,
   vimul,vidiv,viwmul,vimuladd,sf_vqmacc,viwmuladd,vimerge,vimov,
   vsalu,vaalu,vsmul,vsshift,vnclip,sf_vfnrclip,
   vfalu,vfwalu,vfmul,vfdiv,vfwmul,vfmuladd,vfwmuladd,vfsqrt,vfrecp,
   vfcmp,vfminmax,vfsgnj,vfclass,vfmerge,vfmov,
   vfcvtitof,vfcvtftoi,vfwcvtitof,vfwcvtftoi,
   vfwcvtftof,vfncvtitof,vfncvtftoi,vfncvtftof,
   vired,viwred,vfredu,vfredo,vfwredu,vfwredo,
   vmalu,vmpop,vmffs,vmsfs,vmiota,vmidx,vimovvx,vimovxv,vfmovvf,vfmovfv,
   vslideup,vslidedown,vislide1up,vislide1down,vfslide1up,vfslide1down,
   vgather,vcompress,vmov,vector,vandn,vbrev,vbrev8,vrev8,vclz,vctz,vcpop,
   vrol,vror,vwsll,vclmul,vclmulh,vghsh,vgmul,vaesef,vaesem,vaesdf,vaesdm,
   vaeskf1,vaeskf2,vaesz,vsha2ms,vsha2ch,vsha2cl,vsm4k,vsm4r,vsm3me,vsm3c,
   vfncvtbf16,vfwcvtbf16,vfwmaccbf16,sf_vc,sf_vc_se,xt_vgmulxor,xt_vcrcfold,
   xt_vile,xt_vilo,vidota,vfdota,vibdota,vfbdota"))
  "nothing")

(define_bypass 1 "gaisler_gr765_load,gaisler_gr765_imul"
  "gaisler_gr765_store_narrow,gaisler_gr765_store" "riscv_store_data_bypass_p")

(define_bypass 1 "gaisler_gr765_load" "gaisler_gr765_branch")

(define_bypass 5 "gaisler_gr765_alu,gaisler_gr765_clmul,gaisler_gr765_crypto"
  "gaisler_gr765_mtc,gaisler_gr765_i2f")

(define_bypass 5 "gaisler_gr765_fmul,gaisler_gr765_i2f"
  "gaisler_gr765_fpstore,gaisler_gr765_mfc,gaisler_gr765_f2i")
