/* { dg-do compile { target aarch64-*-* } } */
/* { dg-options "-O2 -fdump-rtl-fold_mem_offsets" } */

/* The analysis of the load's base fails in insn 6, after it has
   collected insn 5.  Only insn 7 may be folded into the load.  */

int __RTL (startwith ("fold_mem_offsets"))
f ()
{
(function "f"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 4 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cinsn 5 (set (reg:DI x1) (plus:DI (reg:DI x1) (const_int 16))))
      (cinsn 6 (set (reg:DI x1)
		    (minus:DI (reg:DI x1)
			      (ashift:DI (reg:DI x0) (const_int 3)))))
      (cinsn 7 (set (reg:DI x3) (plus:DI (reg:DI x2) (const_int 32))))
      (cinsn 8 (set (reg:DI x1) (plus:DI (reg:DI x3) (reg:DI x1))))
      (cinsn 9 (set (reg:SI x0) (mem:SI (reg:DI x1) [1 S4 A32])))
      (edge-to exit (flags "FALLTHRU"))
    )
  )
  (crtl
    (return_rtx
      (reg/i:SI x0)
    )
  )
)
}

/* { dg-final { scan-rtl-dump "INSN 9: Memory offset changed from 0 to 32" "fold_mem_offsets" } } */
/* { dg-final { scan-rtl-dump "INSN 7: Constant set to zero" "fold_mem_offsets" } } */
/* { dg-final { scan-rtl-dump-not "INSN 5:" "fold_mem_offsets" } } */
/* { dg-final { scan-assembler "\tadd\tx1, x1, 16\n" } } */
