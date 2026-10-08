/* { dg-do compile { target aarch64*-*-* } } */
/* { dg-options "-O2 -fgcse-after-reload -fdump-rtl-gcse2" } */
/* { dg-final { check-function-bodies "**" "" "" } } */
/* { dg-final { scan-rtl-dump-times "forwarding load from available register:" 2 "gcse2" } } */

/* Q0 holds the stack value across a diamond.  The join uses the old Q1
   before reloading it, so a copy on the incoming edges is not valid.  */

/*
** join_forward:
** ...
**	str	q0, \[x1\]
** ...
*/
void __RTL (startwith ("ira"))
join_forward (void)
{
(function "join_forward"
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
      (clabel 10 1000)
      (cnote 11 [bb 4] NOTE_INSN_BASIC_BLOCK)
      (cinsn 13 (set (reg:DI x4) (plus:DI (reg:DI x5) (const_int 2))))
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

/* A write to D0 also changes the value of Q0.  */

/*
** source_clobber:
** ...
**	ldr	q[0-9]+, \[sp\]
** ...
*/
void __RTL (startwith ("ira"))
source_clobber (void)
{
(function "source_clobber"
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
      (clabel 10 2000)
      (cnote 11 [bb 4] NOTE_INSN_BASIC_BLOCK)
      (cinsn 12 (set (reg:DI v0) (reg:DI v4)))
      (cinsn 13 (set (reg:DI x4) (plus:DI (reg:DI x5) (const_int 2))))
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

/* A partial store on one incoming path invalidates the stack value.  */

/*
** alias_store:
** ...
**	ldr	q[0-9]+, \[sp\]
** ...
*/
void __RTL (startwith ("ira"))
alias_store (void)
{
(function "alias_store"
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
      (cinsn 12 (set (mem:SI (reg:DI sp) [0  S4 A32]) (reg:SI x6)))
      (cinsn 13 (set (reg:DI x4) (plus:DI (reg:DI x5) (const_int 2))))
      (edge-to 5 (flags "FALLTHRU"))
    )
    (block 5
      (edge-from 3)
      (edge-from 4 (flags "FALLTHRU"))
      (clabel 15 3001)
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

/* Q0 holds the value of [sp] on both paths, but only one path stores
   to [sp, 16].  */

/*
** different_address:
** ...
**	ldr	q[0-9]+, \[sp, 16\]
** ...
*/
void __RTL (startwith ("ira"))
different_address (void)
{
(function "different_address"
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
      (cinsn 12 (set (mem:V4SI (plus:DI (reg:DI sp) (const_int 16)) [0  S16 A128])
		     (reg:V4SI v5)))
      (cinsn 13 (set (reg:DI x4) (plus:DI (reg:DI x5) (const_int 2))))
      (edge-to 5 (flags "FALLTHRU"))
    )
    (block 5
      (edge-from 3)
      (edge-from 4 (flags "FALLTHRU"))
      (clabel 15 4001)
      (cnote 16 [bb 5] NOTE_INSN_BASIC_BLOCK)
      (cinsn 17 (set (reg:V4SI v2) (plus:V4SI (reg:V4SI v1) (reg:V4SI v3))))
      (cinsn 18 (set (reg:V4SI v1) (mem:V4SI (plus:DI (reg:DI sp) (const_int 16)) [0  S16 A128])))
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

/* The loop can overwrite the stored value before the reload.  */

/*
** loop_store:
** ...
**	ldr	q[0-9]+, \[sp\]
** ...
*/
void __RTL (startwith ("ira"))
loop_store (void)
{
(function "loop_store"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cinsn 2 (set (reg:DI sp) (plus:DI (reg:DI sp) (const_int -32))))
      (cinsn 3 (set (mem:V4SI (reg:DI sp) [0  S16 A128]) (reg:V4SI v0)))
      (edge-to 3 (flags "FALLTHRU"))
    )
    (block 3
      (edge-from 2 (flags "FALLTHRU"))
      (edge-from 4)
      (clabel 4 5000)
      (cnote 5 [bb 3] NOTE_INSN_BASIC_BLOCK)
      (cinsn 6 (set (reg:CC cc) (compare:CC (reg:SI x0) (const_int 0))))
      (cjump_insn 7 (set (pc) (if_then_else (eq (reg:CC cc) (const_int 0))
					    (label_ref 14) (pc))))
      (edge-to 4 (flags "FALLTHRU"))
      (edge-to 5)
    )
    (block 4
      (edge-from 3 (flags "FALLTHRU"))
      (cnote 8 [bb 4] NOTE_INSN_BASIC_BLOCK)
      (cinsn 9 (set (mem:SI (reg:DI sp) [0  S4 A32]) (reg:SI x6)))
      (cinsn 10 (set (reg:SI x0) (plus:SI (reg:SI x0) (const_int -1))))
      (cjump_insn 11 (set (pc) (label_ref 4)))
      (edge-to 3)
    )
    (cbarrier 12)
    (block 5
      (edge-from 3)
      (clabel 14 5001)
      (cnote 15 [bb 5] NOTE_INSN_BASIC_BLOCK)
      (cinsn 16 (set (reg:V4SI v1) (mem:V4SI (reg:DI sp) [0  S16 A128])))
      (cinsn 17 (set (mem:V4SI (reg:DI x1) [0  S16 A128]) (reg:V4SI v1)))
      (cinsn 18 (set (reg:DI sp) (plus:DI (reg:DI sp) (const_int 32))))
      (edge-to exit (flags "FALLTHRU"))
    )
  )
)
}

/* The entry store anchors the value across a loop that preserves Q0 and
   the stack slot.  The exit uses Q1 before the reload.  */

/*
** loop_forward:
** ...
**	str	q0, \[x1\]
** ...
*/
void __RTL (startwith ("ira"))
loop_forward (void)
{
(function "loop_forward"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cinsn 2 (set (reg:DI sp) (plus:DI (reg:DI sp) (const_int -32))))
      (cinsn 3 (set (mem:V4SI (reg:DI sp) [0  S16 A128]) (reg:V4SI v0)))
      (edge-to 3 (flags "FALLTHRU"))
    )
    (block 3
      (edge-from 2 (flags "FALLTHRU"))
      (edge-from 4)
      (clabel 4 6000)
      (cnote 5 [bb 3] NOTE_INSN_BASIC_BLOCK)
      (cinsn 6 (set (reg:CC cc) (compare:CC (reg:SI x0) (const_int 0))))
      (cjump_insn 7 (set (pc) (if_then_else (eq (reg:CC cc) (const_int 0))
					    (label_ref 14) (pc))))
      (edge-to 4 (flags "FALLTHRU"))
      (edge-to 5)
    )
    (block 4
      (edge-from 3 (flags "FALLTHRU"))
      (cnote 8 [bb 4] NOTE_INSN_BASIC_BLOCK)
      (cinsn 9 (set (reg:DI x4) (plus:DI (reg:DI x4) (const_int 1))))
      (cinsn 10 (set (reg:SI x0) (plus:SI (reg:SI x0) (const_int -1))))
      (cjump_insn 11 (set (pc) (label_ref 4)))
      (edge-to 3)
    )
    (cbarrier 12)
    (block 5
      (edge-from 3)
      (clabel 14 6001)
      (cnote 15 [bb 5] NOTE_INSN_BASIC_BLOCK)
      (cinsn 19 (set (reg:V4SI v2) (plus:V4SI (reg:V4SI v1) (reg:V4SI v3))))
      (cinsn 16 (set (reg:V4SI v1) (mem:V4SI (reg:DI sp) [0  S16 A128])))
      (cinsn 17 (set (mem:V4SI (reg:DI x1) [0  S16 A128]) (reg:V4SI v1)))
      (cinsn 20 (set (mem:V4SI (reg:DI x2) [0  S16 A128]) (reg:V4SI v2)))
      (cinsn 21 (set (mem:V4SI (reg:DI x3) [0  S16 A128]) (reg:V4SI v0)))
      (cinsn 22 (set (mem:DI (reg:DI x7) [0  S8 A64]) (reg:DI x4)))
      (cinsn 18 (set (reg:DI sp) (plus:DI (reg:DI sp) (const_int 32))))
      (edge-to exit (flags "FALLTHRU"))
    )
  )
)
}
