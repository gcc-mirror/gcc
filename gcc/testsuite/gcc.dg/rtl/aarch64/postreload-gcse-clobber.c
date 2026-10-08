/* { dg-do compile { target aarch64*-*-* } } */
/* { dg-options "-O2 -fgcse-after-reload -fdump-rtl-gcse2" } */
/* { dg-final { scan-rtl-dump-times "forwarding load from available register:" 2 "gcse2" } } */
/* { dg-final { scan-rtl-dump-not "generating" "gcse2" } } */

/* A call to a const function on one path preserves X21 but clobbers the
   upper half of V8.  The join block uses the old destinations before the
   reloads, so copies on the incoming edges are not valid.  */

void __RTL (startwith ("ira"))
call (void)
{
(function "call"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cinsn 2 (set (reg:DI sp) (plus:DI (reg:DI sp) (const_int -48))))
      (cinsn 3 (set (mem:V16QI (plus:DI (reg:DI sp) (const_int 32)) [0  S16 A128])
		    (reg:V16QI v8)))
      (cinsn 4 (set (mem:DI (reg:DI sp) [0  S8 A64]) (reg:DI x21)))
      (cinsn 5 (set (reg:CC cc) (compare:CC (reg:SI x0) (const_int 0))))
      (cjump_insn 6 (set (pc) (if_then_else (eq (reg:CC cc) (const_int 0))
					    (label_ref 20) (pc))))
      (edge-to 3 (flags "FALLTHRU"))
      (edge-to 4)
    )
    (block 3
      (edge-from 2 (flags "FALLTHRU"))
      (cnote 7 [bb 3] NOTE_INSN_BASIC_BLOCK)
      (ccall_insn/u 8 (parallel
			[(set (reg:DI x0)
			      (call (mem:DI (symbol_ref:DI ("f")) [0  S4 A32])
				    (const_int 0)))
			 (unspec:DI [(const_int 2)] UNSPEC_CALLEE_ABI)
			 (clobber (reg:DI x30))]) (nil) (nil) 0)
      (cinsn 9 (set (reg:DI x4) (reg:DI x0)))
      (cjump_insn 10 (set (pc) (label_ref 30)))
      (edge-to 5)
    )
    (cbarrier 11)
    (block 4
      (edge-from 2)
      (clabel 20 1000)
      (cnote 21 [bb 4] NOTE_INSN_BASIC_BLOCK)
      (cinsn 22 (set (reg:DI x4) (plus:DI (reg:DI x5) (const_int 2))))
      (edge-to 5 (flags "FALLTHRU"))
    )
    (block 5
      (edge-from 3)
      (edge-from 4 (flags "FALLTHRU"))
      (clabel 30 1001)
      (cnote 31 [bb 5] NOTE_INSN_BASIC_BLOCK)
      (cinsn 32 (set (reg:V16QI v2) (plus:V16QI (reg:V16QI v1) (reg:V16QI v3))))
      (cinsn 33 (set (reg:V16QI v1) (mem:V16QI (plus:DI (reg:DI sp) (const_int 32)) [0  S16 A128])))
      (cinsn 34 (set (reg:DI x3) (plus:DI (reg:DI x22) (const_int 1))))
      (cinsn 35 (set (reg:DI x22) (mem:DI (reg:DI sp) [0  S8 A64])))
      (cinsn 36 (set (mem:V16QI (reg:DI x1) [0  S16 A128]) (reg:V16QI v1)))
      (cinsn 37 (set (mem:V16QI (reg:DI x2) [0  S16 A128]) (reg:V16QI v2)))
      (cinsn 38 (set (mem:DI (reg:DI x6) [0  S8 A64]) (reg:DI x22)))
      (cinsn 39 (set (mem:DI (reg:DI x7) [0  S8 A64]) (reg:DI x3)))
      (cinsn 40 (set (mem:DI (reg:DI x8) [0  S8 A64]) (reg:DI x4)))
      (cinsn 41 (set (reg:DI sp) (plus:DI (reg:DI sp) (const_int 48))))
      (edge-to exit (flags "FALLTHRU"))
    )
  )
)
}

/* A write to X1 on one path changes the register pair X0:X1.  The value
   of the other slot is still available in X2:X3.  The join block uses the
   old destinations before the reloads.  */

void __RTL (startwith ("ira"))
pair (void)
{
(function "pair"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cinsn 2 (set (reg:DI sp) (plus:DI (reg:DI sp) (const_int -32))))
      (cinsn 3 (set (mem:TI (reg:DI sp) [0  S16 A128]) (reg:TI x0)))
      (cinsn 4 (set (mem:TI (plus:DI (reg:DI sp) (const_int 16)) [0  S16 A128])
		    (reg:TI x2)))
      (cinsn 5 (set (reg:CC cc) (compare:CC (reg:SI x4) (const_int 0))))
      (cjump_insn 6 (set (pc) (if_then_else (eq (reg:CC cc) (const_int 0))
					    (label_ref 20) (pc))))
      (edge-to 3 (flags "FALLTHRU"))
      (edge-to 4)
    )
    (block 3
      (edge-from 2 (flags "FALLTHRU"))
      (cnote 7 [bb 3] NOTE_INSN_BASIC_BLOCK)
      (cinsn 8 (set (reg:DI x1) (plus:DI (reg:DI x5) (const_int 1))))
      (cjump_insn 9 (set (pc) (label_ref 30)))
      (edge-to 5)
    )
    (cbarrier 10)
    (block 4
      (edge-from 2)
      (clabel 20 2000)
      (cnote 21 [bb 4] NOTE_INSN_BASIC_BLOCK)
      (cinsn 22 (set (reg:DI x16) (plus:DI (reg:DI x5) (const_int 2))))
      (edge-to 5 (flags "FALLTHRU"))
    )
    (block 5
      (edge-from 3)
      (edge-from 4 (flags "FALLTHRU"))
      (clabel 30 2001)
      (cnote 31 [bb 5] NOTE_INSN_BASIC_BLOCK)
      (cinsn 32 (set (reg:DI x12) (plus:DI (reg:DI x6) (reg:DI x7))))
      (cinsn 33 (set (reg:TI x6) (mem:TI (reg:DI sp) [0  S16 A128])))
      (cinsn 34 (set (reg:DI x13) (plus:DI (reg:DI x8) (const_int 1))))
      (cinsn 35 (set (reg:TI x8) (mem:TI (plus:DI (reg:DI sp) (const_int 16)) [0  S16 A128])))
      (cinsn 36 (set (mem:TI (reg:DI x10) [0  S16 A128]) (reg:TI x6)))
      (cinsn 37 (set (mem:TI (reg:DI x11) [0  S16 A128]) (reg:TI x8)))
      (cinsn 38 (set (mem:DI (reg:DI x14) [0  S8 A64]) (reg:DI x12)))
      (cinsn 39 (set (mem:DI (reg:DI x15) [0  S8 A64]) (reg:DI x13)))
      (cinsn 40 (set (mem:DI (reg:DI x17) [0  S8 A64]) (reg:DI x1)))
      (cinsn 41 (set (mem:DI (reg:DI x20) [0  S8 A64]) (reg:DI x16)))
      (cinsn 42 (set (reg:DI sp) (plus:DI (reg:DI sp) (const_int 32))))
      (edge-to exit (flags "FALLTHRU"))
    )
  )
)
}

/* { dg-final { scan-assembler {\tldr\tq[0-9]+, \[sp, 32\]} } } */
/* { dg-final { scan-assembler-not {\tldr\tx22, \[sp\]} } } */
/* { dg-final { scan-assembler {\tldp\tx6, x7, \[sp\]} } } */
/* { dg-final { scan-assembler-not {\tldp\tx8, x9, \[sp, 16\]} } } */
