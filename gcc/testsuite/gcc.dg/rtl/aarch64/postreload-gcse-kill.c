/* { dg-do compile { target aarch64*-*-* } } */
/* { dg-options "-O2 -fgcse-after-reload -fdump-rtl-gcse2" } */
/* { dg-final { scan-rtl-dump-not "forwarding load from available register:" "gcse2" } } */

/* Each reload follows a use of its old destination.  None of the reloads
   can become a copy of the register that held the value.  */

/* X19 holds the value of the slot at the end of block 3, but the only
   predecessor of block 5 is an abnormal edge.  */
void __RTL (startwith ("ira"))
abnormal_only (void)
{
(function "abnormal_only"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cinsn 2 (set (reg:DI sp) (plus:DI (reg:DI sp) (const_int -16))))
      (cinsn 3 (set (mem:DI (reg:DI sp) [0  S8 A64]) (reg:DI x19)))
      (edge-to 3 (flags "FALLTHRU"))
    )
    (block 3
      (edge-from 2 (flags "FALLTHRU"))
      (cnote 6 [bb 3] NOTE_INSN_BASIC_BLOCK)
      (ccall_insn/u 7 (parallel
			[(set (reg:DI x0)
			      (call (mem:DI (symbol_ref:DI ("f")) [0  S4 A32])
				    (const_int 0)))
			 (unspec:DI [(const_int 2)] UNSPEC_CALLEE_ABI)
			 (clobber (reg:DI x30))]) (nil) (nil) 0)
      (edge-to 4 (flags "FALLTHRU"))
      (edge-to 5 (flags "ABNORMAL | ABNORMAL_CALL"))
    )
    (block 4
      (edge-from 3 (flags "FALLTHRU"))
      (cnote 8 [bb 4] NOTE_INSN_BASIC_BLOCK)
      (cinsn 9 (set (mem:DI (reg:DI x8) [0  S8 A64]) (reg:DI x0)))
      (cjump_insn 10 (set (pc) (label_ref 30)))
      (edge-to 6)
    )
    (cbarrier 11)
    (block 5
      (edge-from 3 (flags "ABNORMAL | ABNORMAL_CALL"))
      (clabel 20 1000)
      (cnote 21 [bb 5] NOTE_INSN_BASIC_BLOCK)
      (cinsn 22 (set (reg:DI x3) (plus:DI (reg:DI x22) (const_int 1))))
      (cinsn 23 (set (reg:DI x22) (mem:DI (reg:DI sp) [0  S8 A64])))
      (cinsn 24 (set (mem:DI (reg:DI x6) [0  S8 A64]) (reg:DI x22)))
      (cinsn 25 (set (mem:DI (reg:DI x7) [0  S8 A64]) (reg:DI x3)))
      (edge-to 6 (flags "FALLTHRU"))
    )
    (block 6
      (edge-from 4)
      (edge-from 5 (flags "FALLTHRU"))
      (clabel 30 1001)
      (cnote 31 [bb 6] NOTE_INSN_BASIC_BLOCK)
      (cinsn 32 (set (reg:DI sp) (plus:DI (reg:DI sp) (const_int 16))))
      (edge-to exit (flags "FALLTHRU"))
    )
  )
)
}

/* Both arms store Q0, but one arm then changes Q0.  */
void __RTL (startwith ("ira"))
changed_after_store (void)
{
(function "changed_after_store"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cinsn 2 (set (reg:DI sp) (plus:DI (reg:DI sp) (const_int -32))))
      (cinsn 4 (set (reg:CC cc) (compare:CC (reg:SI x0) (const_int 0))))
      (cjump_insn 5 (set (pc) (if_then_else (eq (reg:CC cc) (const_int 0))
					    (label_ref 10) (pc))))
      (edge-to 3 (flags "FALLTHRU"))
      (edge-to 4)
    )
    (block 3
      (edge-from 2 (flags "FALLTHRU"))
      (cnote 6 [bb 3] NOTE_INSN_BASIC_BLOCK)
      (cinsn 24 (set (mem:V4SI (reg:DI sp) [0  S16 A128]) (reg:V4SI v0)))
      (cinsn 27 (set (reg:V4SI v0) (plus:V4SI (reg:V4SI v0) (reg:V4SI v4))))
      (cjump_insn 8 (set (pc) (label_ref 15)))
      (edge-to 5)
    )
    (cbarrier 9)
    (block 4
      (edge-from 2)
      (clabel 10 2000)
      (cnote 11 [bb 4] NOTE_INSN_BASIC_BLOCK)
      (cinsn 26 (set (mem:V4SI (reg:DI sp) [0  S16 A128]) (reg:V4SI v0)))
      (edge-to 5 (flags "FALLTHRU"))
    )
    (block 5
      (edge-from 3)
      (edge-from 4 (flags "FALLTHRU"))
      (clabel 15 2001)
      (cnote 16 [bb 5] NOTE_INSN_BASIC_BLOCK)
      (cinsn 17 (set (reg:V4SI v2) (plus:V4SI (reg:V4SI v1) (reg:V4SI v3))))
      (cinsn 18 (set (reg:V4SI v1) (mem:V4SI (reg:DI sp) [0  S16 A128])))
      (cinsn 19 (set (mem:V4SI (reg:DI x1) [0  S16 A128]) (reg:V4SI v1)))
      (cinsn 20 (set (mem:V4SI (reg:DI x2) [0  S16 A128]) (reg:V4SI v2)))
      (cinsn 21 (set (mem:V4SI (reg:DI x3) [0  S16 A128]) (reg:V4SI v0)))
      (cinsn 23 (set (reg:DI sp) (plus:DI (reg:DI sp) (const_int 32))))
      (edge-to exit (flags "FALLTHRU"))
    )
  )
)
}

/* Q0 holds the value on both paths, but the join block changes Q0
   before the load.  */
void __RTL (startwith ("ira"))
inblock_reg (void)
{
(function "inblock_reg"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cinsn 2 (set (reg:DI sp) (plus:DI (reg:DI sp) (const_int -32))))
      (cinsn 3 (set (mem:V4SI (reg:DI sp) [0  S16 A128]) (reg:V4SI v0)))
      (cinsn 4 (set (reg:CC cc) (compare:CC (reg:SI x0) (const_int 0))))
      (cjump_insn 5 (set (pc) (if_then_else (eq (reg:CC cc) (const_int 0))
					    (label_ref 10) (pc))))
      (edge-to 3 (flags "FALLTHRU"))
      (edge-to 4)
    )
    (block 3
      (edge-from 2 (flags "FALLTHRU"))
      (cnote 6 [bb 3] NOTE_INSN_BASIC_BLOCK)
      (cinsn 7 (set (reg:DI x4) (plus:DI (reg:DI x5) (const_int 1))))
      (cjump_insn 8 (set (pc) (label_ref 15)))
      (edge-to 5)
    )
    (cbarrier 9)
    (block 4
      (edge-from 2)
      (clabel 10 3000)
      (cnote 11 [bb 4] NOTE_INSN_BASIC_BLOCK)
      (cinsn 13 (set (reg:DI x4) (plus:DI (reg:DI x5) (const_int 2))))
      (edge-to 5 (flags "FALLTHRU"))
    )
    (block 5
      (edge-from 3)
      (edge-from 4 (flags "FALLTHRU"))
      (clabel 15 3001)
      (cnote 16 [bb 5] NOTE_INSN_BASIC_BLOCK)
      (cinsn 24 (set (reg:V4SI v0) (plus:V4SI (reg:V4SI v0) (reg:V4SI v4))))
      (cinsn 17 (set (reg:V4SI v2) (plus:V4SI (reg:V4SI v1) (reg:V4SI v3))))
      (cinsn 18 (set (reg:V4SI v1) (mem:V4SI (reg:DI sp) [0  S16 A128])))
      (cinsn 19 (set (mem:V4SI (reg:DI x1) [0  S16 A128]) (reg:V4SI v1)))
      (cinsn 20 (set (mem:V4SI (reg:DI x2) [0  S16 A128]) (reg:V4SI v2)))
      (cinsn 21 (set (mem:V4SI (reg:DI x3) [0  S16 A128]) (reg:V4SI v0)))
      (cinsn 22 (set (mem:DI (reg:DI x7) [0  S8 A64]) (reg:DI x4)))
      (cinsn 23 (set (reg:DI sp) (plus:DI (reg:DI sp) (const_int 32))))
      (edge-to exit (flags "FALLTHRU"))
    )
  )
)
}

/* The join block stores to the slot before the load.  */
void __RTL (startwith ("ira"))
inblock_mem (void)
{
(function "inblock_mem"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cinsn 2 (set (reg:DI sp) (plus:DI (reg:DI sp) (const_int -32))))
      (cinsn 3 (set (mem:V4SI (reg:DI sp) [0  S16 A128]) (reg:V4SI v0)))
      (cinsn 4 (set (reg:CC cc) (compare:CC (reg:SI x0) (const_int 0))))
      (cjump_insn 5 (set (pc) (if_then_else (eq (reg:CC cc) (const_int 0))
					    (label_ref 10) (pc))))
      (edge-to 3 (flags "FALLTHRU"))
      (edge-to 4)
    )
    (block 3
      (edge-from 2 (flags "FALLTHRU"))
      (cnote 6 [bb 3] NOTE_INSN_BASIC_BLOCK)
      (cinsn 7 (set (reg:DI x4) (plus:DI (reg:DI x5) (const_int 1))))
      (cjump_insn 8 (set (pc) (label_ref 15)))
      (edge-to 5)
    )
    (cbarrier 9)
    (block 4
      (edge-from 2)
      (clabel 10 4000)
      (cnote 11 [bb 4] NOTE_INSN_BASIC_BLOCK)
      (cinsn 13 (set (reg:DI x4) (plus:DI (reg:DI x5) (const_int 2))))
      (edge-to 5 (flags "FALLTHRU"))
    )
    (block 5
      (edge-from 3)
      (edge-from 4 (flags "FALLTHRU"))
      (clabel 15 4001)
      (cnote 16 [bb 5] NOTE_INSN_BASIC_BLOCK)
      (cinsn 24 (set (mem:SI (reg:DI sp) [0  S4 A32]) (reg:SI x6)))
      (cinsn 17 (set (reg:V4SI v2) (plus:V4SI (reg:V4SI v1) (reg:V4SI v3))))
      (cinsn 18 (set (reg:V4SI v1) (mem:V4SI (reg:DI sp) [0  S16 A128])))
      (cinsn 19 (set (mem:V4SI (reg:DI x1) [0  S16 A128]) (reg:V4SI v1)))
      (cinsn 20 (set (mem:V4SI (reg:DI x2) [0  S16 A128]) (reg:V4SI v2)))
      (cinsn 21 (set (mem:V4SI (reg:DI x3) [0  S16 A128]) (reg:V4SI v0)))
      (cinsn 22 (set (mem:DI (reg:DI x7) [0  S8 A64]) (reg:DI x4)))
      (cinsn 23 (set (reg:DI sp) (plus:DI (reg:DI sp) (const_int 32))))
      (edge-to exit (flags "FALLTHRU"))
    )
  )
)
}

/* X19 holds the value of the slot on all paths into block 5, but one of
   them is an abnormal edge.  Block 6 has only a normal predecessor.  */
void __RTL (startwith ("ira"))
abnsucc (void)
{
(function "abnsucc"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cinsn 2 (set (reg:DI sp) (plus:DI (reg:DI sp) (const_int -16))))
      (cinsn 3 (set (mem:DI (reg:DI sp) [0  S8 A64]) (reg:DI x19)))
      (cinsn 4 (set (reg:CC cc) (compare:CC (reg:SI x1) (const_int 0))))
      (cjump_insn 5 (set (pc) (if_then_else (eq (reg:CC cc) (const_int 0))
					    (label_ref 20) (pc))))
      (edge-to 3 (flags "FALLTHRU"))
      (edge-to 5)
    )
    (block 3
      (edge-from 2 (flags "FALLTHRU"))
      (cnote 6 [bb 3] NOTE_INSN_BASIC_BLOCK)
      (ccall_insn/u 7 (parallel
			[(set (reg:DI x0)
			      (call (mem:DI (symbol_ref:DI ("f")) [0  S4 A32])
				    (const_int 0)))
			 (unspec:DI [(const_int 2)] UNSPEC_CALLEE_ABI)
			 (clobber (reg:DI x30))]) (nil) (nil) 0)
      (edge-to 4 (flags "FALLTHRU"))
      (edge-to 5 (flags "ABNORMAL | ABNORMAL_CALL"))
    )
    (block 4
      (edge-from 3 (flags "FALLTHRU"))
      (cnote 8 [bb 4] NOTE_INSN_BASIC_BLOCK)
      (cinsn 9 (set (reg:DI x4) (plus:DI (reg:DI x0) (const_int 1))))
      (edge-to 5 (flags "FALLTHRU"))
    )
    (block 5
      (edge-from 2)
      (edge-from 4 (flags "FALLTHRU"))
      (edge-from 3 (flags "ABNORMAL | ABNORMAL_CALL"))
      (clabel 20 5000)
      (cnote 21 [bb 5] NOTE_INSN_BASIC_BLOCK)
      (cinsn 22 (set (reg:CC cc) (compare:CC (reg:SI x2) (const_int 0))))
      (cjump_insn 23 (set (pc) (if_then_else (eq (reg:CC cc) (const_int 0))
					     (label_ref 30) (pc))))
      (edge-to 6 (flags "FALLTHRU"))
      (edge-to 7)
    )
    (block 6
      (edge-from 5 (flags "FALLTHRU"))
      (cnote 24 [bb 6] NOTE_INSN_BASIC_BLOCK)
      (cinsn 25 (set (reg:DI x3) (plus:DI (reg:DI x22) (const_int 1))))
      (cinsn 26 (set (reg:DI x22) (mem:DI (reg:DI sp) [0  S8 A64])))
      (cinsn 27 (set (mem:DI (reg:DI x6) [0  S8 A64]) (reg:DI x22)))
      (cinsn 28 (set (mem:DI (reg:DI x7) [0  S8 A64]) (reg:DI x3)))
      (edge-to 7 (flags "FALLTHRU"))
    )
    (block 7
      (edge-from 5)
      (edge-from 6 (flags "FALLTHRU"))
      (clabel 30 5001)
      (cnote 31 [bb 7] NOTE_INSN_BASIC_BLOCK)
      (cinsn 32 (set (mem:DI (reg:DI x8) [0  S8 A64]) (reg:DI x4)))
      (cinsn 33 (set (reg:DI sp) (plus:DI (reg:DI sp) (const_int 16))))
      (edge-to exit (flags "FALLTHRU"))
    )
  )
)
}
