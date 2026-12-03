/* PR rtl-optimization/129216 */
/* { dg-do run { target { { i?86-*-* x86_64-*-* } && lp64 } } } */
/* { dg-options "-O2" } */

/* As in pr129216.c, but the cmov in insn 16 is sign-extended.  After the
   constant is substituted into it, the SIGN_EXTEND of r102 must not become
   a ZERO_EXTEND because of the nonzero bits that reg_stat records for r102
   at insn 14.  */

long __RTL (startwith ("combine")) __attribute__ ((noipa, sysv_abi))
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
      (cinsn 16 (set (reg:DI <4>)
                  (sign_extend:DI
                    (if_then_else:SI (eq (reg:CCZ flags) (const_int 0))
                                     (reg:SI <2>) (reg:SI <0>)))))
      (cinsn 21 (set (reg:DI <7>) (sign_extend:DI (reg:SI <5>))))
      (cinsn 20 (parallel [(set (reg:DI <6>)
                                (plus:DI (reg:DI <4>) (reg:DI <7>)))
                           (clobber (reg:CC flags))]))
      (cinsn 17 (set (reg/i:DI ax) (reg:DI <6>)))
      (cinsn 18 (use (reg/i:DI ax)))
      (edge-to exit (flags "FALLTHRU"))
    ) ;; block 2
  ) ;; insn-chain
  (crtl (return_rtx (reg/i:DI ax)))
) ;; function "f"
}

int
main (void)
{
  if (f (1, -7) != -7)
    __builtin_abort ();
  return 0;
}
