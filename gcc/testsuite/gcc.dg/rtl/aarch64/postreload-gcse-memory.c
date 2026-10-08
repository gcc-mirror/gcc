/* { dg-do compile { target aarch64*-*-* } } */
/* { dg-options "-O2 -fgcse-after-reload --param max-gcse-memory=0 -fdump-rtl-gcse2" } */
/* { dg-final { scan-rtl-dump "not computing the availability of" "gcse2" } } */
/* { dg-final { scan-rtl-dump-not "forwarding load from available register:" "gcse2" } } */

/* V0 holds the slot across three diamonds, and each join reloads it after
   a use of the old destination.  The availability bitmaps need more memory
   than max-gcse-memory allows, so none of the reloads becomes a copy.  */

void __RTL (startwith ("ira"))
memory_limit (void)
{
(function "memory_limit"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cinsn 2 (set (reg:DI sp) (plus:DI (reg:DI sp) (const_int -16))))
      (cinsn 3 (set (mem:V4SI (reg:DI sp) [0  S16 A128]) (reg:V4SI v0)))
      (cinsn 4 (set (reg:CC cc) (compare:CC (reg:SI x0) (const_int 0))))
      (cjump_insn 5 (set (pc) (if_then_else (eq (reg:CC cc) (const_int 0))
					    (label_ref 1004) (pc))))
      (edge-to 3 (flags "FALLTHRU"))
      (edge-to 4)
    )
    (block 3
      (edge-from 2 (flags "FALLTHRU"))
      (cnote 6 [bb 3] NOTE_INSN_BASIC_BLOCK)
      (cinsn 7 (set (reg:DI x4) (plus:DI (reg:DI x4) (const_int 1))))
      (cjump_insn 8 (set (pc) (label_ref 1005)))
      (edge-to 5)
    )
    (cbarrier 9)
    (block 4
      (edge-from 2)
      (clabel 1004 1004)
      (cnote 10 [bb 4] NOTE_INSN_BASIC_BLOCK)
      (cinsn 11 (set (reg:DI x4) (plus:DI (reg:DI x4) (const_int 2))))
      (edge-to 5 (flags "FALLTHRU"))
    )
    (block 5
      (edge-from 3)
      (edge-from 4 (flags "FALLTHRU"))
      (clabel 1005 1005)
      (cnote 12 [bb 5] NOTE_INSN_BASIC_BLOCK)
      (cinsn 13 (set (reg:V4SI v30) (plus:V4SI (reg:V4SI v30) (reg:V4SI v31))))
      (cinsn 14 (set (reg:V4SI v31) (mem:V4SI (reg:DI sp) [0  S16 A128])))
      (cinsn 15 (set (reg:V4SI v30) (plus:V4SI (reg:V4SI v30) (reg:V4SI v31))))
      (cinsn 16 (set (reg:V4SI v31) (plus:V4SI (reg:V4SI v31) (reg:V4SI v29))))
      (cinsn 17 (set (reg:CC cc) (compare:CC (reg:SI x0) (const_int 0))))
      (cjump_insn 18 (set (pc) (if_then_else (eq (reg:CC cc) (const_int 0))
					     (label_ref 1007) (pc))))
      (edge-to 6 (flags "FALLTHRU"))
      (edge-to 7)
    )
    (block 6
      (edge-from 5 (flags "FALLTHRU"))
      (cnote 19 [bb 6] NOTE_INSN_BASIC_BLOCK)
      (cinsn 20 (set (reg:DI x4) (plus:DI (reg:DI x4) (const_int 1))))
      (cjump_insn 21 (set (pc) (label_ref 1008)))
      (edge-to 8)
    )
    (cbarrier 22)
    (block 7
      (edge-from 5)
      (clabel 1007 1007)
      (cnote 23 [bb 7] NOTE_INSN_BASIC_BLOCK)
      (cinsn 24 (set (reg:DI x4) (plus:DI (reg:DI x4) (const_int 2))))
      (edge-to 8 (flags "FALLTHRU"))
    )
    (block 8
      (edge-from 6)
      (edge-from 7 (flags "FALLTHRU"))
      (clabel 1008 1008)
      (cnote 25 [bb 8] NOTE_INSN_BASIC_BLOCK)
      (cinsn 26 (set (reg:V4SI v30) (plus:V4SI (reg:V4SI v30) (reg:V4SI v31))))
      (cinsn 27 (set (reg:V4SI v31) (mem:V4SI (reg:DI sp) [0  S16 A128])))
      (cinsn 28 (set (reg:V4SI v30) (plus:V4SI (reg:V4SI v30) (reg:V4SI v31))))
      (cinsn 29 (set (reg:V4SI v31) (plus:V4SI (reg:V4SI v31) (reg:V4SI v29))))
      (cinsn 30 (set (reg:CC cc) (compare:CC (reg:SI x0) (const_int 0))))
      (cjump_insn 31 (set (pc) (if_then_else (eq (reg:CC cc) (const_int 0))
					     (label_ref 1010) (pc))))
      (edge-to 9 (flags "FALLTHRU"))
      (edge-to 10)
    )
    (block 9
      (edge-from 8 (flags "FALLTHRU"))
      (cnote 32 [bb 9] NOTE_INSN_BASIC_BLOCK)
      (cinsn 33 (set (reg:DI x4) (plus:DI (reg:DI x4) (const_int 1))))
      (cjump_insn 34 (set (pc) (label_ref 1011)))
      (edge-to 11)
    )
    (cbarrier 35)
    (block 10
      (edge-from 8)
      (clabel 1010 1010)
      (cnote 36 [bb 10] NOTE_INSN_BASIC_BLOCK)
      (cinsn 37 (set (reg:DI x4) (plus:DI (reg:DI x4) (const_int 2))))
      (edge-to 11 (flags "FALLTHRU"))
    )
    (block 11
      (edge-from 9)
      (edge-from 10 (flags "FALLTHRU"))
      (clabel 1011 1011)
      (cnote 38 [bb 11] NOTE_INSN_BASIC_BLOCK)
      (cinsn 39 (set (reg:V4SI v30) (plus:V4SI (reg:V4SI v30) (reg:V4SI v31))))
      (cinsn 40 (set (reg:V4SI v31) (mem:V4SI (reg:DI sp) [0  S16 A128])))
      (cinsn 41 (set (reg:V4SI v30) (plus:V4SI (reg:V4SI v30) (reg:V4SI v31))))
      (cinsn 42 (set (reg:V4SI v31) (plus:V4SI (reg:V4SI v31) (reg:V4SI v29))))
      (cinsn 43 (set (mem:V4SI (reg:DI x1) [0  S16 A128]) (reg:V4SI v30)))
      (cinsn 44 (set (mem:DI (reg:DI x2) [0  S8 A64]) (reg:DI x4)))
      (cinsn 45 (set (reg:DI sp) (plus:DI (reg:DI sp) (const_int 16))))
      (edge-to exit (flags "FALLTHRU"))
    )
  )
)
}
