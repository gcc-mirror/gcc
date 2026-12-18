/* { dg-do compile { target aarch64-*-* } } */
/* { dg-options "-O2" } */

void __RTL (startwith ("ldp_fusion1"))
incdec_phi (void *arg)
{
(function "incdec_phi"
  (param "arg"
    (DECL_RTL (reg/f:DI <160> [ arg ]))
    (DECL_RTL_INCOMING (reg:DI x0 [ arg ])))
  (insn-chain
    (cnote 1 NOTE_INSN_DELETED)
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 2 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cinsn 30 (set (reg/f:DI <160> [ arg ])
                    (reg:DI x0 [ arg ])))
      (cinsn 21 (set (reg:DI <17>)
                    (mem:DI (post_inc:DI (reg/f:DI <160> [ arg ]))
                            [0 S8 A8]))
                 (expr_list:REG_INC (reg/f:DI <160> [ arg ])))
      (cinsn 22 (set (reg:DI <18>)
                    (mem:DI (post_dec:DI (reg/f:DI <160> [ arg ]))
                            [0 S8 A8]))
                 (expr_list:REG_INC (reg/f:DI <160> [ arg ])))
      (cjump_insn 24 (set (pc)
                    (if_then_else (eq (reg:DI x1)
                            (const_int 0))
                        (label_ref 50)
                        (pc))))
      (edge-to 3 (flags "FALLTHRU"))
      (edge-to 4)
    )
    (block 3
      (edge-from 2 (flags "FALLTHRU"))
      (cnote 26 [bb 3] NOTE_INSN_BASIC_BLOCK)
      (cjump_insn 27 (set (pc) (label_ref 60)))
      (edge-to 5)
    )
    (cbarrier 28)
    (block 4
      (edge-from 2)
      (clabel 50 50)
      (cnote 33 [bb 4] NOTE_INSN_BASIC_BLOCK)
      (cjump_insn 34 (set (pc) (label_ref 60)))
      (edge-to 5)
    )
    (cbarrier 35)
    (block 5
      (edge-from 3)
      (edge-from 4)
      (clabel 60 60)
      (cnote 41 [bb 5] NOTE_INSN_BASIC_BLOCK)
      (cinsn 42 (set (reg:DI <20>)
                    (mem:DI (reg/f:DI <160> [ arg ]) [0 S8 A8])))
      (edge-to exit (flags "FALLTHRU"))
    )
  )
) 
}
