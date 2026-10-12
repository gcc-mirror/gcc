/* { dg-do run { target { { i?86-*-* x86_64-*-* } && lp64 } } } */
/* { dg-options "-O2 -mbranch-cost=5 --param=max-rtl-if-conversion-unpredictable-cost=100 -fdump-rtl-ce1" } */

/* The else arm copies r to x, redefines r and then compares y, a copy
   of x, with the new r.  r is dead after the else arm.  The comparison
   must see the incoming r, so z is (r > p ? a : b).  */

int __RTL (startwith ("ce1")) g (int c, int r, int p, int a, int b)
{
(function "g"
  (param "c"
    (DECL_RTL (reg/v:SI <0> [ c ]))
    (DECL_RTL_INCOMING (reg:SI di [ c ])))
  (param "r"
    (DECL_RTL (reg/v:SI <1> [ r ]))
    (DECL_RTL_INCOMING (reg:SI si [ r ])))
  (param "p"
    (DECL_RTL (reg/v:SI <2> [ p ]))
    (DECL_RTL_INCOMING (reg:SI dx [ p ])))
  (param "a"
    (DECL_RTL (reg/v:SI <9> [ a ]))
    (DECL_RTL_INCOMING (reg:SI cx [ a ])))
  (param "b"
    (DECL_RTL (reg/v:SI <10> [ b ]))
    (DECL_RTL_INCOMING (reg:SI r8 [ b ])))
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 3 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cinsn 4 (set (reg/v:SI <0> [ c ]) (reg:SI di [ c ])))
      (cinsn 5 (set (reg/v:SI <1> [ r ]) (reg:SI si [ r ])))
      (cinsn 6 (set (reg/v:SI <2> [ p ]) (reg:SI dx [ p ])))
      (cinsn 36 (set (reg/v:SI <9> [ a ]) (reg:SI cx [ a ])))
      (cinsn 37 (set (reg/v:SI <10> [ b ]) (reg:SI r8 [ b ])))
      (cnote 7 NOTE_INSN_FUNCTION_BEG)
      (cinsn 8 (set (reg:SI <6>) (const_int 7)))
      (cinsn 9 (set (reg:CCZ flags)
                    (compare:CCZ (reg/v:SI <0> [ c ]) (const_int 0))))
      (cjump_insn 10 (set (pc)
                    (if_then_else (eq (reg:CCZ flags) (const_int 0))
                        (label_ref 20)
                        (pc))))
      (edge-to 3 (flags "FALLTHRU"))
      (edge-to 4)
    ) ;; block 2
    (block 3
      (edge-from 2 (flags "FALLTHRU"))
      (cnote 11 [bb 3] NOTE_INSN_BASIC_BLOCK)
      (cinsn 12 (set (reg:SI <5>) (reg/v:SI <9> [ a ])))
      (cinsn 13 (set (reg:SI <6>) (reg/v:SI <2> [ p ])))
      (edge-to 5 (flags "FALLTHRU"))
    ) ;; block 3
    (block 4
      (edge-from 2)
      (clabel 20 2)
      (cnote 21 [bb 4] NOTE_INSN_BASIC_BLOCK)
      (cinsn 22 (set (reg:SI <3>) (reg/v:SI <1> [ r ])))
      (cinsn 23 (set (reg/v:SI <1> [ r ]) (reg/v:SI <2> [ p ])))
      (cinsn 24 (set (reg:SI <4>) (reg:SI <3>)))
      (cinsn 25 (set (reg:CCGC flags)
                     (compare:CCGC (reg:SI <4>) (reg/v:SI <1> [ r ]))))
      (cinsn 26 (set (reg:SI <5>)
                     (if_then_else:SI (gt (reg:CCGC flags) (const_int 0))
                         (reg/v:SI <9> [ a ])
                         (reg/v:SI <10> [ b ]))))
      (edge-to 5 (flags "FALLTHRU"))
    ) ;; block 4
    (block 5
      (edge-from 3 (flags "FALLTHRU"))
      (edge-from 4 (flags "FALLTHRU"))
      (cnote 31 [bb 5] NOTE_INSN_BASIC_BLOCK)
      (cinsn 32 (parallel [(set (reg:SI <7>)
                                (ashift:SI (reg:SI <5>) (const_int 8)))
                           (clobber (reg:CC flags))]))
      (cinsn 33 (parallel [(set (reg:SI <8>)
                                (plus:SI (reg:SI <7>) (reg:SI <6>)))
                           (clobber (reg:CC flags))]))
      (cinsn 34 (set (reg/i:SI ax) (reg:SI <8>)))
      (cinsn 35 (use (reg/i:SI ax)))
      (edge-to exit (flags "FALLTHRU"))
    ) ;; block 5
  ) ;; insn-chain
  (crtl
    (return_rtx
      (reg/i:SI ax)
    ) ;; return_rtx
  ) ;; crtl
) ;; function
}

int
main (void)
{
  for (int c = 0; c < 2; c++)
    for (int r = -3; r <= 3; r++)
      for (int p = -3; p <= 3; p++)
	if (g (c, r, p, 11, 22)
	    != (c ? (11 << 8) + p : ((r > p ? 11 : 22) << 8) + 7))
	  __builtin_abort ();
  return 0;
}

/* { dg-final { scan-rtl-dump "if-conversion succeeded through noce_convert_multiple_sets" "ce1" } } */
