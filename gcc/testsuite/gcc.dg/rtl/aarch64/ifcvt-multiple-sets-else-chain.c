/* { dg-do run { target aarch64*-*-* } } */
/* { dg-options "-O2 -fdump-rtl-ce1" } */

/* The else arm copies r to x, redefines r and then reads x through y
   next to the new r.  r is dead after the else arm.  It runs when c == 0,
   so GE holds for the flags of the outer comparison and z is the incoming
   r.  noce_convert_multiple_sets must not rewire the use of the incoming r
   to the new r.  */

int __RTL (startwith ("ce1")) f (int c, int r, int p)
{
(function "f"
  (param "c"
    (DECL_RTL (reg/v:SI <0> [ c ]))
    (DECL_RTL_INCOMING (reg:SI x0 [ c ])))
  (param "r"
    (DECL_RTL (reg/v:SI <1> [ r ]))
    (DECL_RTL_INCOMING (reg:SI x1 [ r ])))
  (param "p"
    (DECL_RTL (reg/v:SI <2> [ p ]))
    (DECL_RTL_INCOMING (reg:SI x2 [ p ])))
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 3 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cinsn 4 (set (reg/v:SI <0> [ c ]) (reg:SI x0 [ c ])))
      (cinsn 5 (set (reg/v:SI <1> [ r ]) (reg:SI x1 [ r ])))
      (cinsn 6 (set (reg/v:SI <2> [ p ]) (reg:SI x2 [ p ])))
      (cnote 7 NOTE_INSN_FUNCTION_BEG)
      (cinsn 8 (set (reg:SI <6>) (const_int 7)))
      (cinsn 9 (set (reg:CC cc)
                    (compare:CC (reg/v:SI <0> [ c ]) (const_int 0))))
      (cjump_insn 10 (set (pc)
                    (if_then_else (eq (reg:CC cc) (const_int 0))
                        (label_ref 20)
                        (pc))))
      (edge-to 3 (flags "FALLTHRU"))
      (edge-to 4)
    ) ;; block 2
    (block 3
      (edge-from 2 (flags "FALLTHRU"))
      (cnote 11 [bb 3] NOTE_INSN_BASIC_BLOCK)
      (cinsn 12 (set (reg:SI <5>) (const_int 100)))
      (cinsn 13 (set (reg:SI <6>) (reg/v:SI <2> [ p ])))
      (edge-to 5 (flags "FALLTHRU"))
    ) ;; block 3
    (block 4
      (edge-from 2)
      (clabel 20 2)
      (cnote 21 [bb 4] NOTE_INSN_BASIC_BLOCK)
      (cinsn 22 (set (reg:SI <3>) (reg/v:SI <1> [ r ])))
      (cinsn 23 (set (reg/v:SI <1> [ r ])
                     (plus:SI (reg/v:SI <2> [ p ]) (const_int 1))))
      (cinsn 24 (set (reg:SI <4>) (reg:SI <3>)))
      (cinsn 25 (set (reg:SI <5>)
                     (if_then_else:SI (ge (reg:CC cc) (const_int 0))
                         (reg:SI <4>)
                         (reg/v:SI <1> [ r ]))))
      (edge-to 5 (flags "FALLTHRU"))
    ) ;; block 4
    (block 5
      (edge-from 3 (flags "FALLTHRU"))
      (edge-from 4 (flags "FALLTHRU"))
      (cnote 31 [bb 5] NOTE_INSN_BASIC_BLOCK)
      (cinsn 32 (set (reg:SI <7>) (ashift:SI (reg:SI <5>) (const_int 8))))
      (cinsn 33 (set (reg:SI <8>) (plus:SI (reg:SI <7>) (reg:SI <6>))))
      (cinsn 34 (set (reg/i:SI x0) (reg:SI <8>)))
      (cinsn 35 (use (reg/i:SI x0)))
      (edge-to exit (flags "FALLTHRU"))
    ) ;; block 5
  ) ;; insn-chain
) ;; function
}

int
main (void)
{
  for (int c = 0; c < 2; c++)
    for (int r = -3; r <= 3; r++)
      for (int p = -3; p <= 3; p++)
	if (f (c, r, p) != (c ? 100 * 256 + p : r * 256 + 7))
	  __builtin_abort ();
  return 0;
}

/* { dg-final { scan-rtl-dump "if-conversion succeeded through noce_convert_multiple_sets" "ce1" } } */
