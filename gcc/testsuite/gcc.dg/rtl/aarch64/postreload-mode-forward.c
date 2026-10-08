/* { dg-do compile { target aarch64*-*-* } } */
/* { dg-options "-O2 -mtune=generic-armv9-a -fno-schedule-insns2" } */
/* { dg-final { check-function-bodies "**" "" "" } } */

/* Postreload replaces a load with a register that holds the loaded bytes
   in another mode of the same size.  generic-armv9-a makes moves between
   general and FP registers cheaper than loads.  */

/*
** int_to_float:
**	str	x2, \[x0\]
**	str	x2, \[x1\]
**	ret
*/
void __RTL (startwith ("ira"))
int_to_float (void)
{
(function "int_to_float"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cinsn 2 (set (mem:DI (reg:DI x0) [0  S8 A64]) (reg:DI x2)))
      (cinsn 3 (set (reg:DF v0) (mem:DF (reg:DI x0) [0  S8 A64])))
      (cinsn 4 (set (mem:DF (reg:DI x1) [0  S8 A64]) (reg:DF v0)))
      (edge-to exit (flags "FALLTHRU"))
    )
  )
)
}

/*
** float_to_int:
**	str	x2, \[x0\]
**	str	x2, \[x1\]
**	ret
*/
void __RTL (startwith ("ira"))
float_to_int (void)
{
(function "float_to_int"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cinsn 2 (set (mem:DF (reg:DI x0) [0  S8 A64]) (reg:DF x2)))
      (cinsn 3 (set (reg:DI x3) (mem:DI (reg:DI x0) [0  S8 A64])))
      (cinsn 4 (set (mem:DI (reg:DI x1) [0  S8 A64]) (reg:DI x3)))
      (edge-to exit (flags "FALLTHRU"))
    )
  )
)
}

/*
** vector_elements:
**	str	q0, \[x0\]
**	str	q0, \[x1\]
**	ret
*/
void __RTL (startwith ("ira"))
vector_elements (void)
{
(function "vector_elements"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cinsn 2 (set (mem:V4SI (reg:DI x0) [0  S16 A128]) (reg:V4SI v0)))
      (cinsn 3 (set (reg:V2DI v1) (mem:V2DI (reg:DI x0) [0  S16 A128])))
      (cinsn 4 (set (mem:V2DI (reg:DI x1) [0  S16 A128]) (reg:V2DI v1)))
      (edge-to exit (flags "FALLTHRU"))
    )
  )
)
}

/*
** scalar_to_vector:
**	str	q0, \[x0\]
**	str	q0, \[x1\]
**	ret
*/
void __RTL (startwith ("ira"))
scalar_to_vector (void)
{
(function "scalar_to_vector"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cinsn 2 (set (mem:TI (reg:DI x0) [0  S16 A128]) (reg:TI v0)))
      (cinsn 3 (set (reg:V2DI v1) (mem:V2DI (reg:DI x0) [0  S16 A128])))
      (cinsn 4 (set (mem:V2DI (reg:DI x1) [0  S16 A128]) (reg:V2DI v1)))
      (edge-to exit (flags "FALLTHRU"))
    )
  )
)
}

/*
** gpr_pair:
**	stp	x2, x3, \[x0\]
**	mov	x4, x2
**	mov	x5, x3
**	stp	x4, x5, \[x1\]
**	ret
*/
void __RTL (startwith ("ira"))
gpr_pair (void)
{
(function "gpr_pair"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cinsn 2 (set (mem:TI (reg:DI x0) [0  S16 A128]) (reg:TI x2)))
      (cinsn 3 (set (reg:TF x4) (mem:TF (reg:DI x0) [0  S16 A128])))
      (cinsn 4 (set (mem:TF (reg:DI x1) [0  S16 A128]) (reg:TF x4)))
      (edge-to exit (flags "FALLTHRU"))
    )
  )
)
}

/* The load also takes the value from an earlier load in another mode.  */

/*
** load_to_load:
**	ldr	q0, \[x0\]
**	str	q0, \[x1\]
**	str	q0, \[x2\]
**	ret
*/
void __RTL (startwith ("ira"))
load_to_load (void)
{
(function "load_to_load"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cinsn 2 (set (reg:TI v0) (mem:TI (reg:DI x0) [0  S16 A128])))
      (cinsn 3 (set (reg:V2DI v1) (mem:V2DI (reg:DI x0) [0  S16 A128])))
      (cinsn 4 (set (mem:TI (reg:DI x1) [0  S16 A128]) (reg:TI v0)))
      (cinsn 5 (set (mem:V2DI (reg:DI x2) [0  S16 A128]) (reg:V2DI v1)))
      (edge-to exit (flags "FALLTHRU"))
    )
  )
)
}

/*
** clobbered:
**	str	q0, \[x0\]
**	ldr	q1, \[x0\]
**	str	q1, \[x1\]
**	ret
*/
void __RTL (startwith ("ira"))
clobbered (void)
{
(function "clobbered"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cinsn 2 (set (mem:V4SI (reg:DI x0) [0  S16 A128]) (reg:V4SI v0)))
      (cinsn 3 (set (reg:V4SI v0) (reg:V4SI v2)))
      (cinsn 4 (set (reg:V2DI v1) (mem:V2DI (reg:DI x0) [0  S16 A128])))
      (cinsn 5 (set (mem:V2DI (reg:DI x1) [0  S16 A128]) (reg:V2DI v1)))
      (edge-to exit (flags "FALLTHRU"))
    )
  )
)
}

/*
** alias_store:
**	str	q0, \[x0\]
**	str	w2, \[x0\]
**	ldr	q1, \[x0\]
**	str	q1, \[x1\]
**	ret
*/
void __RTL (startwith ("ira"))
alias_store (void)
{
(function "alias_store"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cinsn 2 (set (mem:V4SI (reg:DI x0) [0  S16 A128]) (reg:V4SI v0)))
      (cinsn 3 (set (mem:SI (reg:DI x0) [0  S4 A32]) (reg:SI x2)))
      (cinsn 4 (set (reg:V2DI v1) (mem:V2DI (reg:DI x0) [0  S16 A128])))
      (cinsn 5 (set (mem:V2DI (reg:DI x1) [0  S16 A128]) (reg:V2DI v1)))
      (edge-to exit (flags "FALLTHRU"))
    )
  )
)
}

/* V2x8QI occupies two D registers, so Q0 does not hold the V16QI value.  */

/*
** partial_struct:
**	stp	d0, d1, \[x0\]
**	ldr	q2, \[x0\]
**	str	q2, \[x1\]
**	ret
*/
void __RTL (startwith ("ira"))
partial_struct (void)
{
(function "partial_struct"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cinsn 2 (set (mem:V2x8QI (reg:DI x0) [0  S16 A64]) (reg:V2x8QI v0)))
      (cinsn 3 (set (reg:V16QI v2) (mem:V16QI (reg:DI x0) [0  S16 A128])))
      (cinsn 4 (set (mem:V16QI (reg:DI x1) [0  S16 A128]) (reg:V16QI v2)))
      (edge-to exit (flags "FALLTHRU"))
    )
  )
)
}
