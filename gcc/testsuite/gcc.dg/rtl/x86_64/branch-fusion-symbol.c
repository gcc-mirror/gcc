/* { dg-do compile { target { { i?86-*-* x86_64-*-* } && lp64 } } } */
/* { dg-options "-O2 -mtune=znver3 -fno-pic -fdep-fusion -fdump-rtl-dep_fusion2" } */

/* The symbol is encoded as an immediate with a relocation.  */
int __RTL (startwith ("dep_fusion2")) cmp_symbolic_imm (void)
{
(function "cmp_symbolic_imm"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cnote 2 NOTE_INSN_FUNCTION_BEG)
      (cinsn 3 (set (reg:CC flags) (compare:CC (mem:DI (reg:DI ax) [0 MEM S8
          A8]) (symbol_ref:DI ("addr_symbol") [flags 0x2]))))
      (cjump_insn 4 (set (pc)
        (if_then_else (eq (reg:CC flags) (const_int 0))
          (label_ref 10) (pc))))
      (edge-to 3 (flags "FALLTHRU"))
      (edge-to 4))
    (block 3
      (edge-from 2 (flags "FALLTHRU"))
      (cnote 5 [bb 3] NOTE_INSN_BASIC_BLOCK)
      (cinsn 6 (set (reg:SI ax) (const_int 0)))
      (cinsn 7 (use (reg/i:SI ax)))
      (cjump_insn 8 (simple_return))
      (edge-to exit))
    (cbarrier 9)
    (block 4
      (edge-from 2)
      (clabel 10 1100)
      (cnote 11 [bb 4] NOTE_INSN_BASIC_BLOCK)
      (cinsn 12 (set (reg:SI ax) (const_int 1)))
      (cinsn 13 (use (reg/i:SI ax)))
      (cjump_insn 14 (simple_return))
      (edge-to exit))
    (cbarrier 15))
  (crtl (return_rtx (reg/i:SI ax))))
}

/* { dg-final { scan-rtl-dump-not "jump_insn/s" "dep_fusion2" } } */
