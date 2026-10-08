/* { dg-do compile { target aarch64*-*-* } } */
/* { dg-options "-O2 -fgcse-after-reload -fdump-rtl-gcse2" } */
/* { dg-final { check-function-bodies "**" "" "" } } */
/* { dg-final { scan-rtl-dump-times "forwarding load from available register:" 1 "gcse2" } } */

/* Each arm writes a different value to the stack, but Q0 holds that value
   on both incoming paths.  Neither store dominates the join.  */

/*
** same_register:
** ...
**	str	q0, \[x1\]
** ...
*/
void __RTL (startwith ("ira"))
same_register (void)
{
(function "same_register"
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
      (cinsn 7 (set (reg:DI x4) (plus:DI (reg:DI x5) (const_int 1))))
      (cinsn 27 (set (reg:V4SI v0) (plus:V4SI (reg:V4SI v0) (reg:V4SI v4))))
      (cinsn 24 (set (mem:V4SI (reg:DI sp) [0  S16 A128]) (reg:V4SI v0)))
      (cjump_insn 8 (set (pc) (label_ref 15)))
      (edge-to 5)
    )
    (cbarrier 9)
    (block 4
      (edge-from 2)
      (clabel 10 1000)
      (cnote 11 [bb 4] NOTE_INSN_BASIC_BLOCK)
      (cinsn 13 (set (reg:DI x4) (plus:DI (reg:DI x5) (const_int 2))))
      (cinsn 25 (set (reg:V4SI v0) (minus:V4SI (reg:V4SI v0) (reg:V4SI v4))))
      (cinsn 26 (set (mem:V4SI (reg:DI sp) [0  S16 A128]) (reg:V4SI v0)))
      (edge-to 5 (flags "FALLTHRU"))
    )
    (block 5
      (edge-from 3)
      (edge-from 4 (flags "FALLTHRU"))
      (clabel 15 1001)
      (cnote 16 [bb 5] NOTE_INSN_BASIC_BLOCK)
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

/* The expression is available on both paths, but in different registers.
   The join uses the old Q1, so edge copies cannot replace the load either.  */

/*
** different_registers:
** ...
**	ldr	q[0-9]+, \[sp\]
** ...
*/
void __RTL (startwith ("ira"))
different_registers (void)
{
(function "different_registers"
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
      (cinsn 7 (set (reg:DI x4) (plus:DI (reg:DI x5) (const_int 1))))
      (cinsn 27 (set (reg:V4SI v0) (plus:V4SI (reg:V4SI v0) (reg:V4SI v4))))
      (cinsn 24 (set (mem:V4SI (reg:DI sp) [0  S16 A128]) (reg:V4SI v0)))
      (cjump_insn 8 (set (pc) (label_ref 15)))
      (edge-to 5)
    )
    (cbarrier 9)
    (block 4
      (edge-from 2)
      (clabel 10 2000)
      (cnote 11 [bb 4] NOTE_INSN_BASIC_BLOCK)
      (cinsn 13 (set (reg:DI x4) (plus:DI (reg:DI x5) (const_int 2))))
      (cinsn 25 (set (reg:V4SI v0) (minus:V4SI (reg:V4SI v0) (reg:V4SI v4))))
      (cinsn 26 (set (mem:V4SI (reg:DI sp) [0  S16 A128]) (reg:V4SI v3)))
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
      (cinsn 22 (set (mem:DI (reg:DI x7) [0  S8 A64]) (reg:DI x4)))
      (cinsn 23 (set (reg:DI sp) (plus:DI (reg:DI sp) (const_int 32))))
      (edge-to exit (flags "FALLTHRU"))
    )
  )
)
}
