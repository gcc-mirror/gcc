;; Machine description for RISC-V atomic operations.
;; Copyright (C) 2011-2026 Free Software Foundation, Inc.
;; Contributed by Andrew Waterman (andrew@sifive.com).
;; Based on MIPS target for GNU compiler.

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

;; Memory barrier.

(define_insn "mem_thread_fence_rvwmo"
  [(set (match_operand:BLK 0 "" "")
	(unspec:BLK [(match_dup 0)] UNSPEC_MEMORY_BARRIER))
   (match_operand:SI 1 "const_int_operand" "")]  ;; model
  "!TARGET_ZTSO"
  {
    enum memmodel model = (enum memmodel) INTVAL (operands[1]);
    model = memmodel_base (model);

    if (model == MEMMODEL_SEQ_CST)
	return "fence\trw,rw";
    else if (model == MEMMODEL_ACQ_REL)
	return TARGET_FENCE_TSO ? "fence.tso" : "fence\trw,rw";
    else if (model == MEMMODEL_ACQUIRE)
	return "fence\tr,rw";
    else if (model == MEMMODEL_RELEASE)
	return "fence\trw,w";
    else
	gcc_unreachable ();
  }
  [(set_attr "type" "atomic")
   (set (attr "length") (const_int 4))])

;; Atomic memory operations.

(define_insn "atomic_load_rvwmo<mode>"
  [(set (match_operand:ANYI 0 "register_operand" "=r,r")
	(unspec_volatile:ANYI
	    [(match_operand:ANYI 1 "memory_operand" "th_m_noi,A")
	     (match_operand:SI 2 "const_int_operand" "B2,B1")]
	 UNSPECV_ATOMIC_LOAD))]
  "!TARGET_ZTSO"
  {
    enum memmodel model = (enum memmodel) INTVAL (operands[2]);
    model = memmodel_base (model);

    if (model == MEMMODEL_SEQ_CST)
      return "fence\trw,rw\;"
	     "<load>\t%0,%1\;"
	     "fence\tr,rw";
    if (TARGET_ZALASR && model == MEMMODEL_ACQUIRE)
      return "<load>.aq\t%0,%1";
    if (model == MEMMODEL_ACQUIRE)
      return "<load>\t%0,%1\;"
	     "fence\tr,rw";
    return "<load>\t%0,%1";
  }
  [(set_attr "type" "multi")
   (set (attr "length")
	(symbol_ref "(is_mm_seq_cst (memmodel_from_int (INTVAL (operands[2]))) ? 12
		      : is_mm_acquire (memmodel_from_int (INTVAL (operands[2]))) ? 8
		      : 4)"))])

(define_insn "atomic_load_rvwmo<X:mode><SUBX:mode><code>"
  [(set (match_operand:X 0 "register_operand" "=r,r")
	(cond_extend:X
	    (unspec_volatile:SUBX
		[(match_operand:SUBX 1 "memory_operand" "th_m_noi,A")
		(match_operand:SUBX 2 "const_int_operand" "B2,B1")]
	    UNSPECV_ATOMIC_LOAD)))]
  "!TARGET_ZTSO"
  {
    enum memmodel model = (enum memmodel) INTVAL (operands[2]);
    model = memmodel_base (model);

    if (model == MEMMODEL_SEQ_CST)
      return "fence\trw,rw\;"
	     "<SUBX:load><u>\t%0,%1\;"
	     "fence\tr,rw";
    if (TARGET_ZALASR && model == MEMMODEL_ACQUIRE)
      return "<SUBX:load><u>.aq\t%0,%1";
    if (model == MEMMODEL_ACQUIRE)
      return "<SUBX:load><u>\t%0,%1\;"
	     "fence\tr,rw";
    else
      return "<SUBX:load><u>\t%0,%1";
  }
  [(set_attr "type" "multi")
   (set (attr "length")
	(symbol_ref "(is_mm_seq_cst (memmodel_from_int (INTVAL (operands[2]))) ? 12
		      : is_mm_acquire (memmodel_from_int (INTVAL (operands[2]))) ? 8
		      : 4)"))])

;; Both A6S and A7 can use an RCsc store-release for a seq_cst store.
;; With an ordinary store, the trailing fence supplies the same ordering.
(define_insn "atomic_store_rvwmo<mode>"
  [(set (match_operand:ANYI 0 "memory_operand" "=th_m_noi,A")
	(unspec_volatile:ANYI
	    [(match_operand:ANYI 1 "reg_or_0_operand" "rJ,rJ")
	     (match_operand:SI 2 "const_int_operand" "B4,B3")]
	 UNSPECV_ATOMIC_STORE))]
  "!TARGET_ZTSO"
  {
    enum memmodel model = (enum memmodel) INTVAL (operands[2]);
    model = memmodel_base (model);

    if (riscv_zalasr_store_p (model))
      return "<store>.rl\t%z1,%0";
    if (model == MEMMODEL_SEQ_CST)
      return "fence\trw,w\;"
	     "<store>\t%z1,%0\;"
	     "fence\trw,rw";
    if (model == MEMMODEL_RELEASE)
      return "fence\trw,w\;"
	     "<store>\t%z1,%0";

    return "<store>\t%z1,%0";
  }
  [(set_attr "type" "multi")
   (set (attr "length")
	(cond [(match_test "TARGET_ZALASR") (const_int 4)
	       (match_test "memmodel_base (INTVAL (operands[2]))
			    == MEMMODEL_SEQ_CST") (const_int 12)
	       (match_test "memmodel_base (INTVAL (operands[2]))
			    == MEMMODEL_RELEASE") (const_int 8)]
	      (const_int 4)))])
