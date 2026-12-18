/* { dg-do compile { target aarch64-*-* } } */
/* { dg-options "-O2" } */

register void *global_base asm ("x19");

void __RTL (startwith ("ldp_fusion1"))
incdec_artificial (void *arg)
{
(function "incdec_artificial"
  (param "arg"
    (DECL_RTL (reg/f:DI x19 [ arg ]))
    (DECL_RTL_INCOMING (reg:DI x0 [ arg ])))
  (insn-chain
    (cnote 1 NOTE_INSN_DELETED)
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (edge-to exit (flags "FALLTHRU"))
      (cnote 2 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cinsn 30 (set (reg/f:DI x19 [ arg ])
                    (reg:DI x0 [ arg ])))
      (cinsn 21 (set (reg:DI <17>)
                    (mem:DI (post_inc:DI (reg/f:DI x19 [ arg ]))
                            [0 S8 A8]))
                 (expr_list:REG_INC (reg/f:DI x19 [ arg ])))
      (cinsn 22 (set (reg:DI <18>)
                    (mem:DI (post_dec:DI (reg/f:DI x19 [ arg ]))
                            [0 S8 A8]))
                 (expr_list:REG_INC (reg/f:DI x19 [ arg ])))
    )
  )
)
}
