/* PR rtl-optimization/129216 */
/* { dg-do run { target { { i?86-*-* x86_64-*-* } && lp64 } } } */
/* { dg-options "-O2" } */

/* Combine folds the comparison in insn 14 to a constant and substitutes
   it into its CC user, the cmov in insn 16, which then becomes a copy of
   r102.  r102 is 0 when combine looks at insn 14 (insn 12), but insn 15
   sets it again before the cmov, so the copy must not be folded to 0.  */

int __RTL (startwith ("combine")) __attribute__ ((noipa, sysv_abi))
f (int a, int b)
{
(function "f"
  (param "a"
    (DECL_RTL (reg/v:SI <0> [ a ]))
    (DECL_RTL_INCOMING (reg:SI di [ a ])))
  (param "b"
    (DECL_RTL (reg/v:SI <1> [ b ]))
    (DECL_RTL_INCOMING (reg:SI si [ b ])))
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 6 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cinsn 10 (set (reg:SI <0>) (reg:SI di [ a ])))
      (cinsn 11 (set (reg:SI <1>) (reg:SI si [ b ])))
      (cnote 7 NOTE_INSN_FUNCTION_BEG)
      (cinsn 12 (set (reg:SI <2>) (const_int 0)))
      (cinsn 13 (set (reg:SI <3>) (const_int 5)))
      (cinsn 14 (set (reg:CCZ flags)
                  (compare:CCZ (reg:SI <3>) (const_int 5))))
      ;; Use the first value of r102, so that insn 12 is not deleted.
      (cinsn 19 (set (reg:SI <5>) (reg:SI <2>)))
      (cinsn 15 (set (reg:SI <2>) (reg:SI <1>)))
      (cinsn 16 (set (reg:SI <4>)
                  (if_then_else:SI (eq (reg:CCZ flags) (const_int 0))
                                   (reg:SI <2>) (reg:SI <0>))))
      (cinsn 20 (parallel [(set (reg:SI <6>)
                                (plus:SI (reg:SI <4>) (reg:SI <5>)))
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
  if (f (1, 7) != 7)
    __builtin_abort ();
  return 0;
}
