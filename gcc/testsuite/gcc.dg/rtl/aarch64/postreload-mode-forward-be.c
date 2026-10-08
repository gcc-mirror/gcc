/* { dg-do compile { target aarch64*-*-* } } */
/* { dg-options "-O2 -mbig-endian" } */
/* { dg-final { check-function-bodies "**" "" "" } } */

/* On big-endian targets, Advanced SIMD registers still allow a change
   between vector modes of the same size.  */

/*
** forward_advsimd:
**	str	q0, \[x0\]
**	str	q0, \[x1\]
**	ret
*/
void __RTL (startwith ("ira"))
forward_advsimd (void)
{
(function "forward_advsimd"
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
