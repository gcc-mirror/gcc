/* { dg-do compile { target { { i?86-*-* x86_64-*-* } && ia32 } } } */
/* { dg-options "-O2 -mtune=c86-4g-m7 -fdep-fusion -fdump-rtl-dep_fusion2" } */

/* Exercise memory fusion in 32-bit mode, including the implicit zero
   displacement with EBP and a TEST with explicit displacement.  */

int __RTL (startwith ("dep_fusion2")) cmp_mem_reg (void)
{
(function "cmp_mem_reg"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cnote 2 NOTE_INSN_FUNCTION_BEG)
      (cinsn 3 (set (reg:CC flags) (compare:CC (mem:SI (reg:SI ax) [0 MEM S4
          A8]) (reg:SI dx))))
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
      (clabel 10 100)
      (cnote 11 [bb 4] NOTE_INSN_BASIC_BLOCK)
      (cinsn 12 (set (reg:SI ax) (const_int 1)))
      (cinsn 13 (use (reg/i:SI ax)))
      (cjump_insn 14 (simple_return))
      (edge-to exit))
    (cbarrier 15))
  (crtl (return_rtx (reg/i:SI ax))))
}


int __RTL (startwith ("dep_fusion2")) cmp_mem_imm (void)
{
(function "cmp_mem_imm"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cnote 2 NOTE_INSN_FUNCTION_BEG)
      (cinsn 3 (set (reg:CC flags) (compare:CC (mem:SI (reg:SI ax) [0 MEM S4
          A8]) (const_int 7))))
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
      (clabel 10 200)
      (cnote 11 [bb 4] NOTE_INSN_BASIC_BLOCK)
      (cinsn 12 (set (reg:SI ax) (const_int 1)))
      (cinsn 13 (use (reg/i:SI ax)))
      (cjump_insn 14 (simple_return))
      (edge-to exit))
    (cbarrier 15))
  (crtl (return_rtx (reg/i:SI ax))))
}


int __RTL (startwith ("dep_fusion2")) test_mem_imm (void)
{
(function "test_mem_imm"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cnote 2 NOTE_INSN_FUNCTION_BEG)
      (cinsn 3 (set (reg:CCNO flags) (compare:CCNO (and:SI (mem:SI (reg:SI ax)
          [0 MEM S4 A8]) (const_int 2)) (const_int 0))))
      (cjump_insn 4 (set (pc)
        (if_then_else (eq (reg:CCNO flags) (const_int 0))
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
      (clabel 10 300)
      (cnote 11 [bb 4] NOTE_INSN_BASIC_BLOCK)
      (cinsn 12 (set (reg:SI ax) (const_int 1)))
      (cinsn 13 (use (reg/i:SI ax)))
      (cjump_insn 14 (simple_return))
      (edge-to exit))
    (cbarrier 15))
  (crtl (return_rtx (reg/i:SI ax))))
}


int __RTL (startwith ("dep_fusion2")) cmp_ebp_imm (void)
{
(function "cmp_ebp_imm"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cnote 2 NOTE_INSN_FUNCTION_BEG)
      (cinsn 3 (set (reg:CC flags) (compare:CC (mem:SI (reg:SI bp) [0 MEM S4
          A8]) (const_int 7))))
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
      (clabel 10 400)
      (cnote 11 [bb 4] NOTE_INSN_BASIC_BLOCK)
      (cinsn 12 (set (reg:SI ax) (const_int 1)))
      (cinsn 13 (use (reg/i:SI ax)))
      (cjump_insn 14 (simple_return))
      (edge-to exit))
    (cbarrier 15))
  (crtl (return_rtx (reg/i:SI ax))))
}


int __RTL (startwith ("dep_fusion2")) test_imm_disp (void)
{
(function "test_imm_disp"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cnote 2 NOTE_INSN_FUNCTION_BEG)
      (cinsn 3 (set (reg:CCNO flags) (compare:CCNO (and:SI (mem:SI (plus:DI
          (reg:SI ax) (const_int 128)) [0 MEM S4 A8])
    (const_int 2)) (const_int 0))))
      (cjump_insn 4 (set (pc)
        (if_then_else (eq (reg:CCNO flags) (const_int 0))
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
      (clabel 10 500)
      (cnote 11 [bb 4] NOTE_INSN_BASIC_BLOCK)
      (cinsn 12 (set (reg:SI ax) (const_int 1)))
      (cinsn 13 (use (reg/i:SI ax)))
      (cjump_insn 14 (simple_return))
      (edge-to exit))
    (cbarrier 15))
  (crtl (return_rtx (reg/i:SI ax))))
}


/* { dg-final { scan-rtl-dump-times "jump_insn/s" 3 "dep_fusion2" } } */
