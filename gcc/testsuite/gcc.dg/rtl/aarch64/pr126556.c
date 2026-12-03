/* PR rtl-optimization/126556 */
/* { dg-do compile { target aarch64*-*-* } } */
/* { dg-options "-O2" } */

/* The comparison in insn 11 folds to a constant, which combine substitutes
   into its CC user, insn 12.  There the comparison is the operand of a
   ZERO_EXTEND, which must not be given a CONST_INT.  */

long __RTL (startwith ("combine"))
f (void)
{
(function "f"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 6 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cinsn 10 (set (reg:SI <0>) (const_int 0)))
      (cinsn 11 (set (reg:CC cc) (compare:CC (reg:SI <0>) (const_int 0))))
      (cinsn 12 (set (reg:DI <1>)
                  (zero_extend:DI (gt:SI (reg:CC cc) (const_int 0)))))
      (cinsn 13 (set (reg/i:DI x0) (reg:DI <1>)))
      (cinsn 14 (use (reg/i:DI x0)))
      (edge-to exit (flags "FALLTHRU"))
    ) ;; block 2
  ) ;; insn-chain
  (crtl (return_rtx (reg/i:DI x0)))
) ;; function "f"
}
