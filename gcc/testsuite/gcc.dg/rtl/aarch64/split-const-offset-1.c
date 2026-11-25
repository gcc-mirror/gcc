/* The address constant must not be split out into the narrower I2DEST.  */
/* { dg-do compile { target aarch64*-*-* } } */
/* { dg-require-effective-target lp64 } */
/* { dg-options "-O2 -mlittle-endian" } */
/* { dg-final { check-function-bodies "**" "" "" } } */

/*
** f1:
**	mov	(x[0-9]+), -2147483648
**	str	w[0-9]+, \[x[0-9]+, \1\]
**	ret
*/
void __RTL (startwith ("combine")) f1 (char *p, int z)
{
(function "f1"
  (param "p"
    (DECL_RTL (reg/v:DI <0> [ p ]))
    (DECL_RTL_INCOMING (reg:DI x0 [ p ])))
  (param "z"
    (DECL_RTL (reg/v:SI <1> [ z ]))
    (DECL_RTL_INCOMING (reg:SI x1 [ z ])))
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 5 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cinsn 6 (set (reg:DI <2>) (const_int -2147483648)))
      (cinsn 7 (set (reg:SI <3>) (and:SI (reg:SI <1>) (subreg:SI (reg:DI <2>) 4)))
        (expr_list:REG_DEAD (reg:SI <1>)))
      (cinsn 8 (set (mem:SI (plus:DI (reg:DI <0>) (reg:DI <2>)) [1 S4 A32])
                    (reg:SI <3>))
        (expr_list:REG_DEAD (reg:DI <0>)
          (expr_list:REG_DEAD (reg:DI <2>)
            (expr_list:REG_DEAD (reg:SI <3>)))))
      (edge-to exit (flags "FALLTHRU"))
    )
  )
)
}

/*
** f2:
**	mov	(x[0-9]+), 4294967296
**	str	w[0-9]+, \[x[0-9]+, \1\]
**	ret
*/
void __RTL (startwith ("combine")) f2 (char *p, int z)
{
(function "f2"
  (param "p"
    (DECL_RTL (reg/v:DI <0> [ p ]))
    (DECL_RTL_INCOMING (reg:DI x0 [ p ])))
  (param "z"
    (DECL_RTL (reg/v:SI <1> [ z ]))
    (DECL_RTL_INCOMING (reg:SI x1 [ z ])))
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 5 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cinsn 6 (set (reg:DI <2>) (const_int 4294967296)))
      (cinsn 7 (set (reg:SI <3>) (udiv:SI (reg:SI <1>) (subreg:SI (reg:DI <2>) 4)))
        (expr_list:REG_DEAD (reg:SI <1>)))
      (cinsn 8 (set (mem:SI (plus:DI (reg:DI <0>) (reg:DI <2>)) [1 S4 A32])
                    (reg:SI <3>))
        (expr_list:REG_DEAD (reg:DI <0>)
          (expr_list:REG_DEAD (reg:DI <2>)
            (expr_list:REG_DEAD (reg:SI <3>)))))
      (edge-to exit (flags "FALLTHRU"))
    )
  )
)
}
