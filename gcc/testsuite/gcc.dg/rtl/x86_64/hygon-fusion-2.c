/* { dg-do compile { target { { i?86-*-* x86_64-*-* } && lp64 } } } */
/* { dg-options "-O2 -mtune=c86-4g-m7 -fdep-fusion -fdump-rtl-dep_fusion2" } */

/* Start after register allocation with adjacent recognized instructions.
   Accepted pairs retain SCHED_GROUP_P in the dep_fusion2 dump.  */

int __RTL (startwith ("dep_fusion2")) cmp_imm_disp (void)
{
(function "cmp_imm_disp"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cnote 2 NOTE_INSN_FUNCTION_BEG)
      (cinsn 3 (set (reg:CC flags) (compare:CC (mem:SI (plus:DI (reg:DI ax)
          (const_int 128)) [0 MEM S4 A8]) (const_int 7))))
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
      (clabel 10 1400)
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
          (reg:DI ax) (const_int 128)) [0 MEM S4 A8])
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
      (clabel 10 1500)
      (cnote 11 [bb 4] NOTE_INSN_BASIC_BLOCK)
      (cinsn 12 (set (reg:SI ax) (const_int 1)))
      (cinsn 13 (use (reg/i:SI ax)))
      (cjump_insn 14 (simple_return))
      (edge-to exit))
    (cbarrier 15))
  (crtl (return_rtx (reg/i:SI ax))))
}

int __RTL (startwith ("dep_fusion2")) cmp_rbp_imm (void)
{
(function "cmp_rbp_imm"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cnote 2 NOTE_INSN_FUNCTION_BEG)
      (cinsn 3 (set (reg:CC flags) (compare:CC (mem:SI (reg:DI bp) [0 MEM S4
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
      (clabel 10 1600)
      (cnote 11 [bb 4] NOTE_INSN_BASIC_BLOCK)
      (cinsn 12 (set (reg:SI ax) (const_int 1)))
      (cinsn 13 (use (reg/i:SI ax)))
      (cjump_insn 14 (simple_return))
      (edge-to exit))
    (cbarrier 15))
  (crtl (return_rtx (reg/i:SI ax))))
}

int __RTL (startwith ("dep_fusion2")) test_r13_imm (void)
{
(function "test_r13_imm"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cnote 2 NOTE_INSN_FUNCTION_BEG)
      (cinsn 3 (set (reg:CCNO flags) (compare:CCNO (and:SI (mem:SI (reg:DI
          r13) [0 MEM S4 A8]) (const_int 2)) (const_int 0))))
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
      (clabel 10 1700)
      (cnote 11 [bb 4] NOTE_INSN_BASIC_BLOCK)
      (cinsn 12 (set (reg:SI ax) (const_int 1)))
      (cinsn 13 (use (reg/i:SI ax)))
      (cjump_insn 14 (simple_return))
      (edge-to exit))
    (cbarrier 15))
  (crtl (return_rtx (reg/i:SI ax))))
}

int __RTL (startwith ("dep_fusion2")) cmp_baseless_imm (void)
{
(function "cmp_baseless_imm"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cnote 2 NOTE_INSN_FUNCTION_BEG)
      (cinsn 3 (set (reg:CC flags) (compare:CC (mem:SI (mult:DI (reg:DI cx)
          (const_int 4)) [0 MEM S4 A8]) (const_int 7))))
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
      (clabel 10 1800)
      (cnote 11 [bb 4] NOTE_INSN_BASIC_BLOCK)
      (cinsn 12 (set (reg:SI ax) (const_int 1)))
      (cinsn 13 (use (reg/i:SI ax)))
      (cjump_insn 14 (simple_return))
      (edge-to exit))
    (cbarrier 15))
  (crtl (return_rtx (reg/i:SI ax))))
}

int __RTL (startwith ("dep_fusion2")) cmp_rip (void)
{
(function "cmp_rip"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cnote 2 NOTE_INSN_FUNCTION_BEG)
      (cinsn 3 (set (reg:CC flags) (compare:CC (mem:SI (symbol_ref:DI
          ("m7_fusion_data") [flags 0x2]) [0 MEM S4 A8]) (reg:SI dx))))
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
      (clabel 10 1900)
      (cnote 11 [bb 4] NOTE_INSN_BASIC_BLOCK)
      (cinsn 12 (set (reg:SI ax) (const_int 1)))
      (cinsn 13 (use (reg/i:SI ax)))
      (cjump_insn 14 (simple_return))
      (edge-to exit))
    (cbarrier 15))
  (crtl (return_rtx (reg/i:SI ax))))
}

int __RTL (startwith ("dep_fusion2")) test_rip (void)
{
(function "test_rip"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cnote 2 NOTE_INSN_FUNCTION_BEG)
      (cinsn 3 (set (reg:CCNO flags) (compare:CCNO (and:SI (mem:SI
          (symbol_ref:DI ("m7_fusion_data") [flags 0x2]) [0 MEM S4 A8])
    (reg:SI dx)) (const_int 0))))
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
      (clabel 10 2000)
      (cnote 11 [bb 4] NOTE_INSN_BASIC_BLOCK)
      (cinsn 12 (set (reg:SI ax) (const_int 1)))
      (cinsn 13 (use (reg/i:SI ax)))
      (cjump_insn 14 (simple_return))
      (edge-to exit))
    (cbarrier 15))
  (crtl (return_rtx (reg/i:SI ax))))
}

int __RTL (startwith ("dep_fusion2")) cmp_addr32_too_long (void)
{
(function "cmp_addr32_too_long"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cnote 2 NOTE_INSN_FUNCTION_BEG)
      (cinsn 3 (set (reg:CC flags)
        (compare:CC
          (mem:HI (zero_extend:DI
            (plus:SI (plus:SI (reg:SI r8)
              (mult:SI (reg:SI r12) (const_int 4)))
              (const_int 305419896))) [0 MEM S2 A8])
          (reg:HI r9))))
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
      (clabel 10 2100)
      (cnote 11 [bb 4] NOTE_INSN_BASIC_BLOCK)
      (cinsn 12 (set (reg:SI ax) (const_int 1)))
      (cinsn 13 (use (reg/i:SI ax)))
      (cjump_insn 14 (simple_return))
      (edge-to exit))
    (cbarrier 15))
  (crtl (return_rtx (reg/i:SI ax))))
}

/* Both doubled indices become bases requiring an encoded zero.  */
int __RTL (startwith ("dep_fusion2")) cmp_scaled_bp_imm (void)
{
(function "cmp_scaled_bp_imm"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cnote 2 NOTE_INSN_FUNCTION_BEG)
      (cinsn 3 (set (reg:CC flags) (compare:CC (mem:SI (mult:DI (reg:DI bp)
          (const_int 2)) [0 MEM S4 A8]) (const_int 7))))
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
      (clabel 10 2200)
      (cnote 11 [bb 4] NOTE_INSN_BASIC_BLOCK)
      (cinsn 12 (set (reg:SI ax) (const_int 1)))
      (cinsn 13 (use (reg/i:SI ax)))
      (cjump_insn 14 (simple_return))
      (edge-to exit))
    (cbarrier 15))
  (crtl (return_rtx (reg/i:SI ax))))
}


int __RTL (startwith ("dep_fusion2")) cmp_scaled_r13_imm (void)
{
(function "cmp_scaled_r13_imm"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cnote 2 NOTE_INSN_FUNCTION_BEG)
      (cinsn 3 (set (reg:CC flags) (compare:CC (mem:SI (mult:DI (reg:DI r13)
          (const_int 2)) [0 MEM S4 A8]) (const_int 7))))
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
      (clabel 10 2300)
      (cnote 11 [bb 4] NOTE_INSN_BASIC_BLOCK)
      (cinsn 12 (set (reg:SI ax) (const_int 1)))
      (cinsn 13 (use (reg/i:SI ax)))
      (cjump_insn 14 (simple_return))
      (edge-to exit))
    (cbarrier 15))
  (crtl (return_rtx (reg/i:SI ax))))
}

/* { dg-final { scan-rtl-dump-not "jump_insn/s" "dep_fusion2" } } */
