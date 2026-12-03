/* PR rtl-optimization/126556 */
/* { dg-do run { target { { i?86-*-* x86_64-*-* } && lp64 } } } */
/* { dg-options "-O2 -fdump-rtl-combine-details" } */

/* Combine folds the comparison in insn 14 to a constant and substitutes it
   into its CC user, insn 16, a PARALLEL.  The ZERO_EXTEND of the comparison
   must be folded rather than given a CONST_INT.  The dump needs -details to
   show the patterns that fail to match.  */

int __RTL (startwith ("combine")) __attribute__ ((noipa, sysv_abi))
f (int a)
{
(function "f"
  (param "a"
    (DECL_RTL (reg/v:SI <0> [ a ]))
    (DECL_RTL_INCOMING (reg:SI di [ a ])))
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 6 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cinsn 10 (set (reg:SI <0>) (reg:SI di [ a ])))
      (cnote 7 NOTE_INSN_FUNCTION_BEG)
      (cinsn 13 (set (reg:SI <3>) (const_int 5)))
      (cinsn 14 (set (reg:CCZ flags)
                  (compare:CCZ (reg:SI <3>) (const_int 5))))
      (cinsn 16 (parallel [(set (reg:SI <4>)
                                (zero_extend:SI
                                  (eq:QI (reg:CCZ flags) (const_int 0))))
                           (clobber (reg:CC flags))]))
      (cinsn 20 (parallel [(set (reg:SI <6>)
                                (plus:SI (reg:SI <4>) (reg:SI <0>)))
                           (clobber (reg:CC flags))]))
      (cinsn 17 (set (reg/i:SI ax) (reg:SI <6>)))
      (cinsn 18 (use (reg/i:SI ax)))
      (edge-to exit (flags "FALLTHRU"))
    ) ;; block 2
  ) ;; insn-chain
  (crtl (return_rtx (reg/i:SI ax)))
) ;; function "f"
}

int
main (void)
{
  if (f (6) != 7)
    __builtin_abort ();
  return 0;
}

/* { dg-final { scan-rtl-dump-not "zero_extend:SI \\(const_int" "combine" } } */
