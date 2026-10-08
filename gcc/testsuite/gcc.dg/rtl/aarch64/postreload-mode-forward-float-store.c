/* { dg-do compile { target aarch64*-*-* } } */
/* { dg-options "-O2 -ffloat-store" } */
/* { dg-final { check-function-bodies "**" "" "" } } */

/* -ffloat-store prevents forwarding into and out of floating-point modes,
   including vector ones.  */

/*
** int_to_float:
**	str	x2, \[x0\]
**	ldr	x3, \[x0\]
**	str	x3, \[x1\]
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
      (cinsn 3 (set (reg:DF x3) (mem:DF (reg:DI x0) [0  S8 A64])))
      (cinsn 4 (set (mem:DF (reg:DI x1) [0  S8 A64]) (reg:DF x3)))
      (edge-to exit (flags "FALLTHRU"))
    )
  )
)
}

/*
** float_to_int:
**	str	x2, \[x0\]
**	ldr	x3, \[x0\]
**	str	x3, \[x1\]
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
** int_to_float_vector:
**	str	q0, \[x0\]
**	ldr	q1, \[x0\]
**	str	q1, \[x1\]
**	ret
*/
void __RTL (startwith ("ira"))
int_to_float_vector (void)
{
(function "int_to_float_vector"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cinsn 2 (set (mem:V4SI (reg:DI x0) [0  S16 A128]) (reg:V4SI v0)))
      (cinsn 3 (set (reg:V4SF v1) (mem:V4SF (reg:DI x0) [0  S16 A128])))
      (cinsn 4 (set (mem:V4SF (reg:DI x1) [0  S16 A128]) (reg:V4SF v1)))
      (edge-to exit (flags "FALLTHRU"))
    )
  )
)
}

/*
** float_to_int_vector:
**	str	q0, \[x0\]
**	ldr	q1, \[x0\]
**	str	q1, \[x1\]
**	ret
*/
void __RTL (startwith ("ira"))
float_to_int_vector (void)
{
(function "float_to_int_vector"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cinsn 2 (set (mem:V4SF (reg:DI x0) [0  S16 A128]) (reg:V4SF v0)))
      (cinsn 3 (set (reg:V4SI v1) (mem:V4SI (reg:DI x0) [0  S16 A128])))
      (cinsn 4 (set (mem:V4SI (reg:DI x1) [0  S16 A128]) (reg:V4SI v1)))
      (edge-to exit (flags "FALLTHRU"))
    )
  )
)
}
