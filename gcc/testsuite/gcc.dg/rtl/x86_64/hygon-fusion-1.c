/* { dg-do compile { target { { i?86-*-* x86_64-*-* } && lp64 } } } */
/* { dg-options "-O2 -mtune=c86-4g-m7 -fdep-fusion -fdump-rtl-dep_fusion2" } */

/* Start after register allocation with adjacent recognized instructions.
   Accepted pairs retain SCHED_GROUP_P in the dep_fusion2 dump.  */

int __RTL (startwith ("dep_fusion2")) cmp_mem_reg (void)
{
(function "cmp_mem_reg"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cnote 2 NOTE_INSN_FUNCTION_BEG)
      (cinsn 3 (set (reg:CC flags) (compare:CC (mem:SI (reg:DI ax) [0 MEM S4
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

int __RTL (startwith ("dep_fusion2")) cmp_reg_mem (void)
{
(function "cmp_reg_mem"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cnote 2 NOTE_INSN_FUNCTION_BEG)
      (cinsn 3 (set (reg:CC flags) (compare:CC (reg:SI dx) (mem:SI (reg:DI ax)
          [0 MEM S4 A8]))))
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

int __RTL (startwith ("dep_fusion2")) cmp_mem_imm (void)
{
(function "cmp_mem_imm"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cnote 2 NOTE_INSN_FUNCTION_BEG)
      (cinsn 3 (set (reg:CC flags) (compare:CC (mem:SI (reg:DI ax) [0 MEM S4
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
      (clabel 10 300)
      (cnote 11 [bb 4] NOTE_INSN_BASIC_BLOCK)
      (cinsn 12 (set (reg:SI ax) (const_int 1)))
      (cinsn 13 (use (reg/i:SI ax)))
      (cjump_insn 14 (simple_return))
      (edge-to exit))
    (cbarrier 15))
  (crtl (return_rtx (reg/i:SI ax))))
}

int __RTL (startwith ("dep_fusion2")) test_mem_reg (void)
{
(function "test_mem_reg"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cnote 2 NOTE_INSN_FUNCTION_BEG)
      (cinsn 3 (set (reg:CCNO flags) (compare:CCNO (and:SI (mem:SI (reg:DI ax)
          [0 MEM S4 A8]) (reg:SI dx)) (const_int 0))))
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
      (clabel 10 400)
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
      (cinsn 3 (set (reg:CCNO flags) (compare:CCNO (and:SI (mem:SI (reg:DI ax)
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
      (clabel 10 500)
      (cnote 11 [bb 4] NOTE_INSN_BASIC_BLOCK)
      (cinsn 12 (set (reg:SI ax) (const_int 1)))
      (cinsn 13 (use (reg/i:SI ax)))
      (cjump_insn 14 (simple_return))
      (edge-to exit))
    (cbarrier 15))
  (crtl (return_rtx (reg/i:SI ax))))
}

int __RTL (startwith ("dep_fusion2")) cmp_disp_reg (void)
{
(function "cmp_disp_reg"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cnote 2 NOTE_INSN_FUNCTION_BEG)
      (cinsn 3 (set (reg:CC flags) (compare:CC (mem:SI (plus:DI (reg:DI ax)
          (const_int 128)) [0 MEM S4 A8]) (reg:SI dx))))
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
      (clabel 10 600)
      (cnote 11 [bb 4] NOTE_INSN_BASIC_BLOCK)
      (cinsn 12 (set (reg:SI ax) (const_int 1)))
      (cinsn 13 (use (reg/i:SI ax)))
      (cjump_insn 14 (simple_return))
      (edge-to exit))
    (cbarrier 15))
  (crtl (return_rtx (reg/i:SI ax))))
}

int __RTL (startwith ("dep_fusion2")) test_disp_reg (void)
{
(function "test_disp_reg"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cnote 2 NOTE_INSN_FUNCTION_BEG)
      (cinsn 3 (set (reg:CCNO flags) (compare:CCNO (and:SI (mem:SI (plus:DI
          (reg:DI ax) (const_int 128)) [0 MEM S4 A8])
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
      (clabel 10 700)
      (cnote 11 [bb 4] NOTE_INSN_BASIC_BLOCK)
      (cinsn 12 (set (reg:SI ax) (const_int 1)))
      (cinsn 13 (use (reg/i:SI ax)))
      (cjump_insn 14 (simple_return))
      (edge-to exit))
    (cbarrier 15))
  (crtl (return_rtx (reg/i:SI ax))))
}

int __RTL (startwith ("dep_fusion2")) cmp_index_imm (void)
{
(function "cmp_index_imm"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cnote 2 NOTE_INSN_FUNCTION_BEG)
      (cinsn 3 (set (reg:CC flags) (compare:CC (mem:SI (plus:DI (reg:DI ax)
          (reg:DI cx)) [0 MEM S4 A8]) (const_int 7))))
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
      (clabel 10 800)
      (cnote 11 [bb 4] NOTE_INSN_BASIC_BLOCK)
      (cinsn 12 (set (reg:SI ax) (const_int 1)))
      (cinsn 13 (use (reg/i:SI ax)))
      (cjump_insn 14 (simple_return))
      (edge-to exit))
    (cbarrier 15))
  (crtl (return_rtx (reg/i:SI ax))))
}

int __RTL (startwith ("dep_fusion2")) cmp_qi (void)
{
(function "cmp_qi"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cnote 2 NOTE_INSN_FUNCTION_BEG)
      (cinsn 3 (set (reg:CC flags) (compare:CC (mem:QI (reg:DI ax) [0 MEM S1
          A8]) (reg:QI dx))))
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
      (clabel 10 900)
      (cnote 11 [bb 4] NOTE_INSN_BASIC_BLOCK)
      (cinsn 12 (set (reg:SI ax) (const_int 1)))
      (cinsn 13 (use (reg/i:SI ax)))
      (cjump_insn 14 (simple_return))
      (edge-to exit))
    (cbarrier 15))
  (crtl (return_rtx (reg/i:SI ax))))
}

int __RTL (startwith ("dep_fusion2")) cmp_hi (void)
{
(function "cmp_hi"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cnote 2 NOTE_INSN_FUNCTION_BEG)
      (cinsn 3 (set (reg:CC flags) (compare:CC (mem:HI (reg:DI ax) [0 MEM S2
          A8]) (reg:HI dx))))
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
      (clabel 10 1000)
      (cnote 11 [bb 4] NOTE_INSN_BASIC_BLOCK)
      (cinsn 12 (set (reg:SI ax) (const_int 1)))
      (cinsn 13 (use (reg/i:SI ax)))
      (cjump_insn 14 (simple_return))
      (edge-to exit))
    (cbarrier 15))
  (crtl (return_rtx (reg/i:SI ax))))
}

int __RTL (startwith ("dep_fusion2")) cmp_di (void)
{
(function "cmp_di"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cnote 2 NOTE_INSN_FUNCTION_BEG)
      (cinsn 3 (set (reg:CC flags) (compare:CC (mem:DI (reg:DI ax) [0 MEM S8
          A8]) (reg:DI dx))))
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

int __RTL (startwith ("dep_fusion2")) test_di (void)
{
(function "test_di"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cnote 2 NOTE_INSN_FUNCTION_BEG)
      (cinsn 3 (set (reg:CCNO flags) (compare:CCNO (and:DI (mem:DI (reg:DI ax)
          [0 MEM S8 A8]) (reg:DI dx)) (const_int 0))))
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
      (clabel 10 1200)
      (cnote 11 [bb 4] NOTE_INSN_BASIC_BLOCK)
      (cinsn 12 (set (reg:SI ax) (const_int 1)))
      (cinsn 13 (use (reg/i:SI ax)))
      (cjump_insn 14 (simple_return))
      (edge-to exit))
    (cbarrier 15))
  (crtl (return_rtx (reg/i:SI ax))))
}

int __RTL (startwith ("dep_fusion2")) cmp_addr32_bound (void)
{
(function "cmp_addr32_bound"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cnote 2 NOTE_INSN_FUNCTION_BEG)
      (cinsn 3 (set (reg:CC flags)
        (compare:CC
          (mem:SI (zero_extend:DI
            (plus:SI (plus:SI (reg:SI r8)
              (mult:SI (reg:SI r12) (const_int 4)))
              (const_int 305419896))) [0 MEM S4 A8])
          (reg:SI r9))))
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
      (clabel 10 1300)
      (cnote 11 [bb 4] NOTE_INSN_BASIC_BLOCK)
      (cinsn 12 (set (reg:SI ax) (const_int 1)))
      (cinsn 13 (use (reg/i:SI ax)))
      (cjump_insn 14 (simple_return))
      (edge-to exit))
    (cbarrier 15))
  (crtl (return_rtx (reg/i:SI ax))))
}

/* A doubled CX index can be encoded without a displacement.  */
int __RTL (startwith ("dep_fusion2")) cmp_scaled_cx_imm (void)
{
(function "cmp_scaled_cx_imm"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cnote 2 NOTE_INSN_FUNCTION_BEG)
      (cinsn 3 (set (reg:CC flags) (compare:CC (mem:SI (mult:DI (reg:DI cx)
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
      (clabel 10 1350)
      (cnote 11 [bb 4] NOTE_INSN_BASIC_BLOCK)
      (cinsn 12 (set (reg:SI ax) (const_int 1)))
      (cinsn 13 (use (reg/i:SI ax)))
      (cjump_insn 14 (simple_return))
      (edge-to exit))
    (cbarrier 15))
  (crtl (return_rtx (reg/i:SI ax))))
}

/* { dg-final { scan-rtl-dump-times "jump_insn/s" 14 "dep_fusion2" } } */
