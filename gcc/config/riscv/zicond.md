;; Machine description for the RISC-V Zicond extension
;; Copyright (C) 2022-2026 Free Software Foundation, Inc.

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

(define_code_iterator eq_or_ne [eq ne])
(define_code_attr eqz [(eq "nez") (ne "eqz")])
(define_code_attr nez [(eq "eqz") (ne "nez")])

;; Zicond
(define_insn "*czero.<eqz>.<GPR:mode><X:mode>"
  [(set (match_operand:GPR 0 "register_operand"                      "=r")
        (if_then_else:GPR (eq_or_ne (match_operand:X 1 "register_operand" "r")
                                    (const_int 0))
                          (match_operand:GPR 2 "register_operand"    "r")
                          (const_int 0)))]
  "TARGET_ZICOND"
  "czero.<eqz>\t%0,%2,%1"
[(set_attr "type" "zicond")])

(define_insn "*czero.<nez>.<GPR:mode><X:mode>"
  [(set (match_operand:GPR 0 "register_operand"                     "=r")
        (if_then_else:GPR (eq_or_ne (match_operand:X 1 "register_operand" "r")
                                    (const_int 0))
                          (const_int 0)
                          (match_operand:GPR 2 "register_operand"   "r")))]
  "TARGET_ZICOND"
  "czero.<nez>\t%0,%2,%1"
[(set_attr "type" "zicond")])

;; Special optimization under eq/ne in primitive semantics
(define_insn "*czero.eqz.<GPR:mode><X:mode>.opt1"
  [(set (match_operand:GPR 0 "register_operand"                   "=r")
        (if_then_else:GPR (eq (match_operand:X 1 "register_operand" "r")
                              (const_int 0))
                          (match_operand:GPR 2 "register_operand" "1")
                          (match_operand:GPR 3 "register_operand" "r")))]
  "TARGET_ZICOND && rtx_equal_p (operands[1], operands[2])"
  "czero.eqz\t%0,%3,%1"
[(set_attr "type" "zicond")])

(define_insn "*czero.nez.<GPR:mode><X:mode>.opt2"
  [(set (match_operand:GPR 0 "register_operand"                   "=r")
        (if_then_else:GPR (ne (match_operand:X 1 "register_operand" "r")
                              (const_int 0))
                          (match_operand:GPR 2 "register_operand" "r")
                          (match_operand:GPR 3 "register_operand" "1")))]
  "TARGET_ZICOND && rtx_equal_p (operands[1], operands[3])"
  "czero.eqz\t%0,%2,%1";
[(set_attr "type" "zicond")])

;; Combine creates this form in some cases (particularly the coremark
;; CRC loop).
(define_split
  [(set (match_operand:X 0 "register_operand")
	(and:X (sign_extract:X (match_operand:X 1 "register_operand")
			       (const_int 1)
			       (match_operand 2 "immediate_operand"))
	       (match_operand:X 3 "register_operand")))
   (clobber (match_operand:X 4 "register_operand"))]
  "TARGET_ZICOND && TARGET_ZBS"
  [(set (match_dup 4) (zero_extract:X (match_dup 1) (const_int 1) (match_dup 2)))
   (set (match_dup 0) (if_then_else:X (eq:X (match_dup 4) (const_int 0))
				      (const_int 0)
				      (match_dup 3)))])

(define_split
  [(set (match_operand:X 0 "register_operand")
	(and:X (sign_extract:X (match_operand:X 1 "register_operand")
			       (const_int 1)
			       (match_operand 2 "const_int_operand"))
	       (match_operand:X 3 "register_operand")))
   (clobber (match_operand:X 4 "register_operand"))]
  "TARGET_ZICOND && !TARGET_ZBS && (UINTVAL (operands[2]) < 11)"
  [(set (match_dup 4) (and:X (match_dup 1) (match_dup 2)))
   (set (match_dup 0) (if_then_else:X (eq:X (match_dup 4) (const_int 0))
				      (const_int 0)
				      (match_dup 3)))]
{
  operands[2] = GEN_INT (1 << UINTVAL(operands[2]));
})

;; In some cases gimple can give us a sequence with a logical and
;; of two sCC insns.  This can be implemented with an sCC feeding a
;; conditional zero.
;;
;; AND is commutative, so every form has two variants
(define_split
  [(set (match_operand:X 0 "register_operand")
	(and:X (match_operator:X 1 "equality_operator"
		[(match_operand:X 2 "register_operand") (const_int 0)])
	       (scc_0:X (match_operand:X 3 "register_operand")
			(match_operand:X 4 "reg_or_0_operand"))))
   (clobber (match_operand:X 5 "register_operand"))]
  "TARGET_ZICOND || TARGET_XTHEADCONDMOV"
  [(set (match_dup 5) (scc_0:X (match_dup 3) (match_dup 4)))
   (set (match_dup 0) (if_then_else:X (match_op_dup 1
					[(match_dup 2) (const_int 0)])
				      (const_int 0)
				      (match_dup 5)))]
  { operands[1] = gen_rtx_fmt_ee (GET_CODE (operands[1]) == EQ ? NE : EQ,
				  GET_MODE (operands[1]),
				  operands[2],
				  CONST0_RTX (GET_MODE (operands[1]))); })

(define_split
  [(set (match_operand:X 0 "register_operand")
	(and:X (scc_0:X (match_operand:X 3 "register_operand")
			(match_operand:X 4 "reg_or_0_operand"))
	       (match_operator:X 1 "equality_operator"
		[(match_operand:X 2 "register_operand") (const_int 0)])))
   (clobber (match_operand:X 5 "register_operand"))]
  "TARGET_ZICOND || TARGET_XTHEADCONDMOV"
  [(set (match_dup 5) (scc_0:X (match_dup 3) (match_dup 4)))
   (set (match_dup 0) (if_then_else:X (match_op_dup:X 1
					[(match_dup 2) (const_int 0)])
				      (const_int 0)
				      (match_dup 5)))]
  { operands[1] = gen_rtx_fmt_ee (GET_CODE (operands[1]) == EQ ? NE : EQ,
				  GET_MODE (operands[1]),
				  operands[2],
				  CONST0_RTX (GET_MODE (operands[1]))); })


;; Similarly but GE/GEU which requires (const_int 1) as an operand.
(define_split
  [(set (match_operand:X 0 "register_operand")
	(and:X (match_operator:X 1 "equality_operator"
		[(match_operand:X 2 "register_operand") (const_int 0)])
	       (any_ge:X (match_operand:X 3 "register_operand")
			 (const_int 1))))
   (clobber (match_operand:X 4 "register_operand"))]
  "TARGET_ZICOND || TARGET_XTHEADCONDMOV"
  [(set (match_dup 4) (any_ge:X (match_dup 3) (const_int 1)))
   (set (match_dup 0) (if_then_else:X (match_op_dup:X 1
				       [(match_dup 2) (const_int 0)])
				      (const_int 0)
				      (match_dup 4)))]
  { operands[1] = gen_rtx_fmt_ee (GET_CODE (operands[1]) == EQ ? NE : EQ,
				  GET_MODE (operands[1]),
				  operands[2],
				  CONST0_RTX (GET_MODE (operands[1]))); })

(define_split
  [(set (match_operand:X 0 "register_operand")
	(and:X (any_ge:X (match_operand:X 3 "register_operand")
			 (const_int 1))
	       (match_operator:X 1 "equality_operator"
		[(match_operand:X 2 "register_operand") (const_int 0)])))
   (clobber (match_operand:X 4 "register_operand"))]
  "TARGET_ZICOND || TARGET_XTHEADCONDMOV"
  [(set (match_dup 4) (any_ge:X (match_dup 3) (const_int 1)))
   (set (match_dup 0) (if_then_else:X (match_op_dup:X 1
				       [(match_dup 2) (const_int 0)])
				      (const_int 0)
				      (match_dup 4)))]
  { operands[1] = gen_rtx_fmt_ee (GET_CODE (operands[1]) == EQ ? NE : EQ,
				  GET_MODE (operands[1]),
				  operands[2],
				  CONST0_RTX (GET_MODE (operands[1]))); })

;; Similarly but LU/LTU which allows an arith_operand
(define_split
  [(set (match_operand:X 0 "register_operand")
	(and:X (match_operator:X 1 "equality_operator"
		[(match_operand:X 2 "register_operand") (const_int 0)])
	       (any_lt:X (match_operand:X 3 "register_operand")
			 (match_operand:X 4 "arith_operand"))))
   (clobber (match_operand:X 5 "register_operand"))]
  "TARGET_ZICOND || TARGET_XTHEADCONDMOV"
  [(set (match_dup 5) (any_lt:X (match_dup 3) (match_dup 4)))
   (set (match_dup 0) (if_then_else:X (match_op_dup:X 1
				       [(match_dup 2) (const_int 0)])
				      (const_int 0)
				      (match_dup 5)))]
  { operands[1] = gen_rtx_fmt_ee (GET_CODE (operands[1]) == EQ ? NE : EQ,
				  GET_MODE (operands[1]),
				  operands[2],
				  CONST0_RTX (GET_MODE (operands[1]))); })

(define_split
  [(set (match_operand:X 0 "register_operand")
	(and:X (any_lt:X (match_operand:X 3 "register_operand")
			 (match_operand:X 4 "arith_operand"))
	       (match_operator:X 1 "equality_operator"
		[(match_operand:X 2 "register_operand") (const_int 0)])))
   (clobber (match_operand:X 5 "register_operand"))]
  "TARGET_ZICOND || TARGET_XTHEADCONDMOV"
  [(set (match_dup 5) (any_lt:X (match_dup 3) (match_dup 4)))
   (set (match_dup 0) (if_then_else:X (match_op_dup:X 1
				       [(match_dup 2) (const_int 0)])
				      (const_int 0)
				      (match_dup 5)))]
  { operands[1] = gen_rtx_fmt_ee (GET_CODE (operands[1]) == EQ ? NE : EQ,
				  GET_MODE (operands[1]),
				  operands[2],
				  CONST0_RTX (GET_MODE (operands[1]))); })

;; Finally LE/LEU which requires sle_operand.
(define_split
  [(set (match_operand:X 0 "register_operand")
	(and:X (match_operator:X 1 "equality_operator"
		[(match_operand:X 2 "register_operand") (const_int 0)])
	       (any_le:X (match_operand:X 3 "register_operand")
			 (match_operand:X 4 "sle_operand"))))
   (clobber (match_operand:X 5 "register_operand"))]
  "TARGET_ZICOND || TARGET_XTHEADCONDMOV"
  [(set (match_dup 5) (any_le:X (match_dup 3) (match_dup 4)))
   (set (match_dup 0) (if_then_else:X (match_op_dup:X 1
				       [(match_dup 2) (const_int 0)])
				      (const_int 0)
				      (match_dup 5)))]
  { operands[1] = gen_rtx_fmt_ee (GET_CODE (operands[1]) == EQ ? NE : EQ,
				  GET_MODE (operands[1]),
				  operands[2],
				  CONST0_RTX (GET_MODE (operands[1]))); })

(define_split
  [(set (match_operand:X 0 "register_operand")
	(and:X (any_le:X (match_operand:X 3 "register_operand")
			 (match_operand:X 4 "sle_operand"))
	       (match_operator:X 1 "equality_operator"
		[(match_operand:X 2 "register_operand") (const_int 0)])))
   (clobber (match_operand:X 5 "register_operand"))]
  "TARGET_ZICOND || TARGET_XTHEADCONDMOV"
  [(set (match_dup 5) (any_le:X (match_dup 3) (match_dup 4)))
   (set (match_dup 0) (if_then_else:X (match_op_dup:X 1
				       [(match_dup 2) (const_int 0)])
				      (const_int 0)
				      (match_dup 5)))]
  { operands[1] = gen_rtx_fmt_ee (GET_CODE (operands[1]) == EQ ? NE : EQ,
				  GET_MODE (operands[1]),
				  operands[2],
				  CONST0_RTX (GET_MODE (operands[1]))); })

;; We can splat the sign bit across a GPR with an arithmetic right shift
;; which gives us a 0, -1 result.  We then turn on bit #0 unconditionally
;; which results in 1, -1.  There's probably other cases that could be
;; handled, this seems particularly important though.
(define_split
  [(set (match_operand:X 0 "register_operand")
	(plus:X (if_then_else:X (ge:X (match_operand:X 1 "register_operand")
				      (const_int 0))
				(match_operand 2 "const_int_operand")
				(match_operand 3 "const_int_operand"))
		(match_operand 4 "const_int_operand")))]
  "((TARGET_ZICOND || TARGET_XTHEADCONDMOV)
    && INTVAL (operands[2]) + INTVAL (operands[4]) == 1
    && INTVAL (operands[3]) + INTVAL (operands[4]) == -1)"
  [(set (match_dup 0) (ashiftrt:X (match_dup 1) (match_dup 2)))
   (set (match_dup 0) (ior:X (match_dup 0) (const_int 1)))]
  { operands[2] = GEN_INT (GET_MODE_BITSIZE (word_mode) - 1); })

;; Similarly, but the condition and true/false values are reversed
;;
;; Note the case where the condition is reversed, but not the true/false
;; values.  Or vice versa is not handled because we don't support 4->3
;; splits.
(define_split
  [(set (match_operand:X 0 "register_operand")
	(plus:X (if_then_else:X (lt:X (match_operand:X 1 "register_operand")
				      (const_int 0))
				(match_operand 2 "const_int_operand")
				(match_operand 3 "const_int_operand"))
		(match_operand 4 "const_int_operand")))]
  "((TARGET_ZICOND || TARGET_XTHEADCONDMOV)
    && INTVAL (operands[2]) + INTVAL (operands[4]) == -1
    && INTVAL (operands[3]) + INTVAL (operands[4]) == 1)"
  [(set (match_dup 0) (ashiftrt:X (match_dup 1) (match_dup 2)))
   (set (match_dup 0) (ior:X (match_dup 0) (const_int 1)))]
  { operands[2] = GEN_INT (GET_MODE_BITSIZE (word_mode) - 1); })

;; The next several splitters are mean to capture cases where if
;; conversion was successful, but used a generalized conditional
;; move during the first pass of if-conversion (typically because
;; the conditional branch jumps over multiple sets).
;;
;; If the multiple sets would simplify into a single set, then we
;; would often have been better off not converting during the first
;; pass because we could use a more efficient sequence with a single
;; czero.
;;
;; The basic idea here is to recognize when the two arms of the
;; generalized conditional move have related values and where
;; zero is a neutral operand.
;;
;; We conditionally zero the relevant operand, then emit the
;; operation unconditionally.
;;
;; This is made more complex by the fact that 32-bit ops on rv64
;; have an embedded sign extend.  Even worse, the mode of a shift
;; count is QImode.  These quirks mean we have many more patterns
;; than one might otherwise think we should.
;;
;; This does not handle the 32-bit ops on rv64 like addw right now.
;; It's unclear how to do that safely since we have different modes
;; in the two arms.

;; Simple rv32 or rv64 ops where we can zero either operand to make
;; it neutral.  Two as the common and potentially neutral op in
;; the 2nd if-then-else can be swapped.
(define_split
  [(set (match_operand:X 0 "register_operand")
	(plus:X (if_then_else:X
		  (eq:X (match_operand:X 1 "register_operand") (const_int 0))
		  (match_operand:X 2 "register_operand")
		  (const_int 0))
		(if_then_else:X
		  (ne:X (match_dup 1) (const_int 0))
		  (zero_is_neutral_op:X
		    (match_dup 2)
		    (match_operand:X 3 "register_operand"))
		  (const_int 0))))
   (clobber (match_operand:X 4 "register_operand"))]
  "TARGET_ZICOND || TARGET_XTHEADCONDMOV"
  [(set (match_dup 4) (if_then_else:X (ne:X (match_dup 1) (const_int 0))
				      (match_dup 3)
				      (const_int 0)))
   (set (match_dup 0) (zero_is_neutral_op:X (match_dup 2) (match_dup 4)))])

(define_split
  [(set (match_operand:X 0 "register_operand")
	(plus:X (if_then_else:X
		  (eq:X (match_operand:X 1 "register_operand") (const_int 0))
		  (match_operand:X 2 "register_operand")
		  (const_int 0))
		(if_then_else:X
		  (ne:X (match_dup 1) (const_int 0))
		  (zero_is_neutral_op_c:X
		    (match_operand:X 3 "register_operand")
		    (match_dup 2))
		  (const_int 0))))
   (clobber (match_operand:X 4 "register_operand"))]
  "TARGET_ZICOND || TARGET_XTHEADCONDMOV"
  [(set (match_dup 4) (if_then_else:X (ne:X (match_dup 1) (const_int 0))
				      (match_dup 3)
				      (const_int 0)))
   (set (match_dup 0) (zero_is_neutral_op_c:X (match_dup 2) (match_dup 4)))])

;; This is a separate pattern because the mode on the shift count
;; varies.  I guess we could make it modeless here and check it in
;; the condition.  But that tends to trigger warnings from gen*.
(define_split
  [(set (match_operand:X 0 "register_operand")
	(plus:X (if_then_else:X
		  (eq:X (match_operand:X 1 "register_operand") (const_int 0))
		  (match_operand:X 2 "register_operand")
		  (const_int 0))
		(if_then_else:X
		  (ne:X (match_dup 1) (const_int 0))
		  (any_shift_rotate:X
		    (match_dup 2)
		    (match_operand:QI 3 "register_operand"))
		  (const_int 0))))
   (clobber (match_operand:X 4 "register_operand"))]
  "TARGET_ZICOND || TARGET_XTHEADCONDMOV"
  [(set (match_dup 4) (if_then_else:X (ne:X (match_dup 1) (const_int 0))
				      (match_dup 3)
				      (const_int 0)))
   (set (match_dup 0) (any_shift_rotate:X (match_dup 2) (match_dup 5)))]
  "operands[3] = gen_lowpart (word_mode, operands[3]);
   operands[5] = gen_lowpart (QImode, operands[4]);")

;; AND is special as the czero doesn't produce the neutral operand.  It
;; would be a natural 4->3 split, but combine doesn't support that, so
;; a define_insn_and_split seems to be the safest path forward to address
;; the remaining code quality regression (match.pd approaches will likely
;; have undesirable fallout based on what's been seen in the gcc-16 cycle).
(define_insn_and_split "conditional_and<mode>"
  [(set (match_operand:X 0 "register_operand" "=&r")
	(plus:X (if_then_else:X
		  (eq:X (match_operand:X 1 "register_operand" "r") (const_int 0))
		  (match_operand:X 2 "register_operand" "r")
		  (const_int 0))
		(if_then_else:X
		  (ne:X (match_dup 1) (const_int 0))
		  (and:X
		    (match_dup 2)
		    (match_operand:X 3 "register_operand" "r"))
		  (const_int 0))))]
  "(TARGET_ZICOND || TARGET_XTHEADCONDMOV) && can_create_pseudo_p ()"
  "#"
  "&& 1"
  [(set (match_dup 4) (and:X (match_dup 2) (match_dup 3)))
   (set (match_dup 5) (if_then_else:X (eq:X (match_dup 1) (const_int 0))
				      (match_dup 2)
				      (const_int 0)))
   (set (match_dup 0) (ior:X (match_dup 5) (match_dup 4)))]
  "operands[4] = gen_reg_rtx (word_mode);
   operands[5] = gen_reg_rtx (word_mode);")

;; Same thing, but with operand order reversed
(define_insn_and_split "conditional_rand<mode>"
  [(set (match_operand:X 0 "register_operand" "=&r")
	(plus:X (if_then_else:X
		  (eq:X (match_operand:X 1 "register_operand" "r") (const_int 0))
		  (match_operand:X 2 "register_operand" "r")
		  (const_int 0))
		(if_then_else:X
		  (ne:X (match_dup 1) (const_int 0))
		  (and:X
		    (match_operand:X 3 "register_operand" "r")
		    (match_dup 2))
		  (const_int 0))))]
  "(TARGET_ZICOND || TARGET_XTHEADCONDMOV) && can_create_pseudo_p ()"
  "#"
  "&& 1"
  [(set (match_dup 4) (and:X (match_dup 2) (match_dup 3)))
   (set (match_dup 5) (if_then_else:X (eq:X (match_dup 1) (const_int 0))
				      (match_dup 2)
				      (const_int 0)))
   (set (match_dup 0) (ior:X (match_dup 5) (match_dup 4)))]
  "operands[4] = gen_reg_rtx (word_mode);
   operands[5] = gen_reg_rtx (word_mode);")

;; We want to select between 2^n and 0.  Use an sCC insn to generate 1/0, then
;; left shift that by N to get the final result
(define_split
  [(set (match_operand:X 0 "register_operand")
	(if_then_else:X
	 (scc_0:X (match_operand:X 1 "register_operand")
		  (const_int 0))
	 (match_operand 2 "const_int_operand")
	 (const_int 0)))
   (clobber (match_operand:X 3 "register_operand"))]
  "exact_log2 (INTVAL (operands[2])) >= 0"
  [(set (match_dup 3) (scc_0:X (match_dup 1) (const_int 0)))
   (set (match_dup 0) (ashift:X (match_dup 3) (match_dup 4)))]
  { operands[4] = GEN_INT (exact_log2 (INTVAL (operands[2]))); })

(define_split
  [(set (match_operand:X 0 "register_operand")
	(if_then_else:X
	 (any_gt:X (match_operand:X 1 "register_operand")
		   (match_operand:X 2 "reg_or_0_operand"))
	 (match_operand 3 "const_int_operand")
	 (const_int 0)))
   (clobber (match_operand:X 4 "register_operand"))]
  "exact_log2 (INTVAL (operands[3])) >= 0"
  [(set (match_dup 4) (any_gt:X (match_dup 1) (match_dup 2)))
   (set (match_dup 0) (ashift:X (match_dup 4) (match_dup 5)))]
  { operands[5] = GEN_INT (exact_log2 (INTVAL (operands[3]))); })

(define_split
  [(set (match_operand:X 0 "register_operand")
	(if_then_else:X
	 (any_ge:X (match_operand:X 1 "register_operand")
		   (const_int 1))
	 (match_operand 2 "const_int_operand")
	 (const_int 0)))
   (clobber (match_operand:X 3 "register_operand"))]
  "exact_log2 (INTVAL (operands[2])) >= 0"
  [(set (match_dup 3) (any_ge:X (match_dup 1) (const_int 1)))
   (set (match_dup 0) (ashift:X (match_dup 3) (match_dup 4)))]
  { operands[4] = GEN_INT (exact_log2 (INTVAL (operands[2]))); })

(define_split
  [(set (match_operand:X 0 "register_operand")
	(if_then_else:X
	 (any_lt:X (match_operand:X 1 "register_operand")
		   (match_operand:X 2 "arith_operand"))
	 (match_operand 3 "const_int_operand")
	 (const_int 0)))
   (clobber (match_operand:X 4 "register_operand"))]
  "exact_log2 (INTVAL (operands[3])) >= 0"
  [(set (match_dup 4) (any_lt:X (match_dup 1) (match_dup 2)))
   (set (match_dup 0) (ashift:X (match_dup 4) (match_dup 5)))]
  { operands[5] = GEN_INT (exact_log2 (INTVAL (operands[3]))); })

(define_split
  [(set (match_operand:X 0 "register_operand")
	(if_then_else:X
	 (any_le:X (match_operand:X 1 "register_operand")
		   (match_operand:X 2 "sle_operand"))
	 (match_operand 3 "const_int_operand")
	 (const_int 0)))
   (clobber (match_operand:X 4 "register_operand"))]
  "exact_log2 (INTVAL (operands[3])) >= 0"
  [(set (match_dup 4) (any_le:X (match_dup 1) (match_dup 2)))
   (set (match_dup 0) (ashift:X (match_dup 4) (match_dup 5)))]
  { operands[5] = GEN_INT (exact_log2 (INTVAL (operands[3]))); })

(define_split
  [(set (match_operand:GPR 0 "register_operand")
	(if_then_else:GPR
	  (any_le:X (match_operand:X 1 "register_operand")
		    (match_operand:X 2 "sle<u>_operand"))
	  (match_operand:GPR 3 "register_operand")
	  (const_int 0)))]
  "TARGET_ZICOND && can_create_pseudo_p ()"
  [(set (match_dup 4) (any_le:X (match_dup 1) (match_dup 2)))
   (set (match_dup 0)
	(if_then_else:GPR (ne:X (match_dup 4) (const_int 0))
			  (match_dup 3)
			  (const_int 0)))]
{
  operands[4] = gen_reg_rtx (<X:MODE>mode);
})

(define_split
  [(set (match_operand:GPR 0 "register_operand")
	(if_then_else:GPR
	  (any_gt:X (match_operand:X 1 "register_operand")
		    (match_operand:X 2 "sle<u>_operand"))
	  (match_operand:GPR 3 "register_operand")
	  (const_int 0)))]
  "TARGET_ZICOND && can_create_pseudo_p ()"
  [(set (match_dup 4) (<gt_to_le>:X (match_dup 1) (match_dup 2)))
   (set (match_dup 0)
	(if_then_else:GPR (eq:X (match_dup 4) (const_int 0))
			  (match_dup 3)
			  (const_int 0)))]
{
  operands[4] = gen_reg_rtx (<X:MODE>mode);
})

;; EQ/NE against zero, with the arms in either order.  If -1 is the "else"
;; arm, test the reversed condition.
(define_split
  [(set (match_operand:X 0 "register_operand")
	(plus:X (if_then_else:X (match_operator:X 4 "equality_operator"
				  [(match_operand:X 1 "register_operand")
				   (const_int 0)])
				(match_operand:X 5 "const_int_operand")
				(match_operand:X 6 "const_int_operand"))
		(match_operand:X 2 "register_operand")))
   (clobber (match_operand:X 3 "register_operand"))]
  "TARGET_ZICOND
   && ((operands[5] == CONSTM1_RTX (<MODE>mode)
	&& operands[6] == CONST0_RTX (<MODE>mode))
       || (operands[5] == CONST0_RTX (<MODE>mode)
	   && operands[6] == CONSTM1_RTX (<MODE>mode)))"
  [(set (match_dup 3) (match_dup 4))
   (set (match_dup 0) (minus:X (match_dup 2) (match_dup 3)))]
{
  enum rtx_code code = GET_CODE (operands[4]);
  if (operands[5] == CONST0_RTX (<MODE>mode))
    code = code == EQ ? NE : EQ;
  operands[4] = gen_rtx_fmt_ee (code, <MODE>mode, operands[1], const0_rtx);
})

;; A select between 0 and 3, 5 or 9 is a 0/1 from an scc insn, used as both
;; operands to a shift-add insn.
(define_split
  [(set (match_operand:X 0 "register_operand")
	(if_then_else:X
	  (match_operator:X 1 "int_cmp_operator"
	    [(match_operand:X 2 "register_operand")
	     (match_operand:X 3 "nonmemory_operand")])
	  (match_operand:X 4 "const_int_operand")
	  (match_operand:X 5 "const_int_operand")))
   (clobber (match_operand:X 6 "register_operand"))]
  "TARGET_ZICOND && TARGET_ZBA
   && riscv_flag_select_code (operands[1], operands[4], operands[5]) != UNKNOWN"
  [(set (match_dup 6) (match_dup 7))
   (set (match_dup 0)
	(plus:X (ashift:X (match_dup 6) (match_dup 4))
		(match_dup 6)))]
{
  enum rtx_code code
    = riscv_flag_select_code (operands[1], operands[4], operands[5]);
  operands[7] = gen_rtx_fmt_ee (code, <MODE>mode, operands[2], operands[3]);
  /* Make the 0 arm the false one.  */
  if (operands[4] == const0_rtx)
    std::swap (operands[4], operands[5]);

  operands[4] = GEN_INT (exact_log2 (INTVAL (operands[4]) - 1));
})

(define_insn ""
  [(set (match_operand:X 0 "register_operand" "=r")
	(and:X (neg:X (eq_or_ne (match_operand:X 1 "register_operand" "r")
				(const_int 0)))
	       (match_operand:X 2 "register_operand" "r")))]
  "TARGET_ZICOND"
  "czero.<eqz>\t%0,%2,%1"
  [(set_attr "type" "zicond")])

;; This is not ideal.  The (and ...) subexpression is just a czero, but
;; we can't match it without knowing the register we're testing has a 0/1
;; value, which we can't test in an insn condition.  We really want to
;; match and rewrite the RTL form within combine.  We could do that with
;; simplify-rtx.cc, but that's likely to not be generically a good thing.
;;
;; That low level primitive is often going to flow into an IOR which
;; gives us the opportunity to do a 3->2 split, so we can rewrite
;; immediately in combine and avoid testing pass specific state in an
;; insn condition that lives beyond that single pass
(define_split
  [(set (match_operand:X 0 "register_operand")
	(ior:X (and:X (neg:X (match_operand:X 1 "register_operand"))
		      (match_operand:X 2 "register_operand"))
	       (match_operand:X 3 "register_operand")))
   (clobber (match_operand:X 4 "register_operand"))]
  "TARGET_ZICOND && nonzero_bits (operands[1], word_mode) == 1"
  [(set (match_dup 4) (if_then_else:X (ne:X (match_dup 1) (const_int 0))
				      (match_dup 2)
				      (const_int 0)))
   (set (match_dup 0) (ior:X (match_dup 4) (match_dup 3)))])

(define_split
  [(set (match_operand:X 0 "register_operand")
	(ior:X (and:X (plus:X (match_operand:X 1 "register_operand")
			      (const_int -1))
		      (match_operand:X 2 "register_operand"))
	       (match_operand:X 3 "register_operand")))
   (clobber (match_operand:X 4 "register_operand"))]
  "TARGET_ZICOND && nonzero_bits (operands[1], word_mode) == 1"
  [(set (match_dup 4) (if_then_else:X (eq:X (match_dup 1) (const_int 0))
				      (match_dup 2)
				      (const_int 0)))
   (set (match_dup 0) (ior:X (match_dup 4) (match_dup 3)))])

;; Another form, this time a widening PLUS, same principles apply, lots of
;; SUBREGS in here, it's unavoidable.
;;
;; The SUBREG wrapping operands[1] is necessary to avoid problems with
;; register reloading.  LRA stores via "sw", but reloads via "ld" if
;; we have a paradoxical subreg which leaves the upper 32 bits in an
;; undefined state.
(define_split
  [(set (match_operand:DI 0 "register_operand")
	(sign_extend:DI
	 (plus:SI
	  (subreg:SI
	   (and:DI
	    (subreg:DI (neg:SI (subreg:SI (match_operand:DI 1 "register_operand") 0)) 0)
	    (match_operand:DI 2 "register_operand")) 0)
	   (match_operand:SI 3 "register_operand"))))
   (clobber (match_operand:DI 4 "register_operand"))]
  "!TARGET_BIG_ENDIAN && TARGET_64BIT && TARGET_ZICOND && nonzero_bits (operands[1], DImode) == 1"
  [(set (match_dup 4) (if_then_else:DI (ne:DI (match_dup 1) (const_int 0))
				       (match_dup 2)
				       (const_int 0)))
   (set (match_dup 0) (sign_extend:DI (plus:SI (match_dup 5) (match_dup 3))))]
  {
    operands[5] = gen_lowpart (SImode, operands[4]);
  })
