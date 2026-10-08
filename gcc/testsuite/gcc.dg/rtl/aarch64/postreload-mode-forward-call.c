/* { dg-do compile { target aarch64*-*-* } } */
/* { dg-options "-O2" } */
/* { dg-final { check-function-bodies "**" "" "" } } */

/* A call to a const function preserves the low 64 bits of V8 but not
   the full 128-bit register.  */

/*
** preserved:
** ...
**	str	d8, \[x19\]
**	bl	f
**	str	d8, \[x20\]
** ...
*/
void __RTL (startwith ("ira"))
preserved (void)
{
(function "preserved"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cinsn 2 (set (mem:V8QI (reg:DI x19) [0  S8 A64]) (reg:V8QI v8)))
      (ccall_insn/u 3 (parallel
			[(set (reg:DI x0)
			      (call (mem:DI (symbol_ref:DI ("f")) [0  S4 A32])
				    (const_int 0)))
			 (unspec:DI [(const_int 2)] UNSPEC_CALLEE_ABI)
			 (clobber (reg:DI x30))]) (nil) (nil) 0)
      (cinsn 4 (set (reg:V4HI v1) (mem:V4HI (reg:DI x19) [0  S8 A64])))
      (cinsn 5 (set (mem:V4HI (reg:DI x20) [0  S8 A64]) (reg:V4HI v1)))
      (cinsn 6 (set (mem:DI (reg:DI x21) [0  S8 A64]) (reg:DI x0)))
      (edge-to exit (flags "FALLTHRU"))
    )
  )
)
}

/*
** clobbered:
** ...
**	str	q8, \[x19\]
**	bl	f
**	ldr	q[0-9]+, \[x19\]
** ...
*/
void __RTL (startwith ("ira"))
clobbered (void)
{
(function "clobbered"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cinsn 2 (set (mem:V16QI (reg:DI x19) [0  S16 A128]) (reg:V16QI v8)))
      (ccall_insn/u 3 (parallel
			[(set (reg:DI x0)
			      (call (mem:DI (symbol_ref:DI ("f")) [0  S4 A32])
				    (const_int 0)))
			 (unspec:DI [(const_int 2)] UNSPEC_CALLEE_ABI)
			 (clobber (reg:DI x30))]) (nil) (nil) 0)
      (cinsn 4 (set (reg:V8HI v1) (mem:V8HI (reg:DI x19) [0  S16 A128])))
      (cinsn 5 (set (mem:V8HI (reg:DI x20) [0  S16 A128]) (reg:V8HI v1)))
      (cinsn 6 (set (mem:DI (reg:DI x21) [0  S8 A64]) (reg:DI x0)))
      (edge-to exit (flags "FALLTHRU"))
    )
  )
)
}
