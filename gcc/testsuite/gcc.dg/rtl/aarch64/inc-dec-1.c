/* { dg-do compile { target aarch64-*-* } } */
/* { dg-options "-O2" } */

void __RTL (startwith ("ldp_fusion1"))
incdec (void *arg, unsigned long long x1)
{
(function "incdec"
  (param "arg"
    (DECL_RTL (reg/f:DI <160> [ arg ]))
    (DECL_RTL_INCOMING (reg:DI x0 [ arg ])))
  (param "x1"
    (DECL_RTL (reg:DI <161> [ x1 ]))
    (DECL_RTL_INCOMING (reg:DI x1 [ x1 ])))
  (insn-chain
    (cnote 1 NOTE_INSN_DELETED)
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 2 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cinsn 30 (set (reg/f:DI <160> [ arg ])
                    (reg:DI x0 [ arg ])))
      (cinsn 39 (set (reg:DI <161> [ x1 ])
                    (reg:DI x1 [ x1 ])))
      (cjump_insn 3 (set (pc)
                    (if_then_else (eq (reg:DI x0 [ arg ])
                            (const_int 0))
                        (label_ref 19)
                        (pc))))
      (edge-to 3 (flags "FALLTHRU"))
      (edge-to 6)
    ) ;; block 2
    (block 3
      (edge-from 2 (flags "FALLTHRU"))
      (cnote 6 [bb 3] NOTE_INSN_BASIC_BLOCK)
      (cjump_insn 8 (set (pc)
                    (if_then_else (eq (reg:DI <161> [ x1 ])
                            (const_int 0))
                        (label_ref 9)
                        (pc))))
      (edge-to 4)
      (edge-to 5 (flags "FALLTHRU"))
    ) ;; block 3
    (block 5
      (edge-from 3 (flags "FALLTHRU"))
      (clabel 14 30)
      (cnote 15 [bb 5] NOTE_INSN_BASIC_BLOCK)
      (cjump_insn 17 (set (pc)
                    (label_ref 19)))
      (edge-to 6)
    ) ;; block 5
    (cbarrier 18)
    (block 4
      (edge-from 3)
      (clabel 9 20)
      (cnote 10 [bb 4] NOTE_INSN_BASIC_BLOCK)
      (cjump_insn 12 (set (pc)
                    (label_ref 19)))
      (edge-to 6)
    ) ;; block 4
    (cbarrier 13)
    (block 6
      (edge-from 2)
      (edge-from 4)
      (edge-from 5)
      (clabel 19 40)
      (cnote 20 [bb 6] NOTE_INSN_BASIC_BLOCK)
      (cinsn 21 (set (reg:DI <17>)
                    (mem:DI (post_inc:DI (reg/f:DI <160> [ arg ]))
                            [0  S8 A8]))
                 (expr_list:REG_INC (reg/f:DI <160> [ arg ])))
      (cinsn 22 (set (reg:DI <18>)
                    (mem:DI (post_dec:DI (reg/f:DI <160> [ arg ]))
                            [0  S8 A8]))
                 (expr_list:REG_INC (reg/f:DI <160> [ arg ])))
      (cinsn 23 (set (mem:V2DI (reg/f:DI <160> [ arg ]) [0  S16 A64])
                    (const_vector:V2DI [
                      (const_int 0) repeated x2
                    ])))
      (cjump_insn 24 (set (pc)
                    (if_then_else (eq (reg:DI <161> [ x1 ])
                            (const_int 0))
                        (label_ref 32)
                        (pc))))
      (edge-to 7 (flags "FALLTHRU"))
      (edge-to 8)
    ) ;; block 6
    (block 7
      (edge-from 6 (flags "FALLTHRU"))
      (cnote 26 [bb 7] NOTE_INSN_BASIC_BLOCK)
      (cinsn 38 (set (reg:DI <20>)
                    (mem:DI (reg/f:DI <160> [ arg ]) [0 S8 A8])))
      (edge-to exit (flags "FALLTHRU"))
    ) ;; block 7
    (cbarrier 31)
    (block 8
      (edge-from 6)
      (clabel 32 50)
      (cnote 33 [bb 8] NOTE_INSN_BASIC_BLOCK)
      (cinsn 34 (set (reg:DI <24>)
                    (mem:DI (reg/f:DI <160> [ arg ]) [0 S8 A8])))
      (edge-to exit (flags "FALLTHRU"))
    ) ;; block 8
  ) ;; insn-chain
) ;; function
}
