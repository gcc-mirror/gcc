/* PR target/129479 */
/* { dg-do assemble { target { lp64 && apxf } } } */
/* { dg-options "-O2 -mapx-features=ndd -mtune-ctrl=enable_ndd_mem" } */

/* jM rejects these zero-extending AND addresses without a base register,
   since the address size prefix, SIB and disp32 with an imm32 exceed
   15 bytes.  LRA must not reload such an address, which it cannot do
   without APX NF.  C code gets a ZERO_EXTEND address instead, so start
   at IRA.  */

int __RTL (startwith ("ira")) r1 (unsigned long i)
{
(function "r1"
  (param "i" (DECL_RTL (reg/v:DI <0> [ i ])) (DECL_RTL_INCOMING (reg:DI di [ i ])))
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 3 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cinsn 4 (set (reg/v:DI <0> [ i ]) (reg:DI di [ i ])))
      (cnote 2 NOTE_INSN_FUNCTION_BEG)
      (cinsn 8 (parallel [(set (reg:SI <1>) (plus:SI (mem:SI (and:DI (ashift:DI (reg/v:DI <0> [ i ]) (const_int 2)) (const_int 4294967292)) [1 S4 A32]) (const_int 100000))) (clobber (reg:CC flags))]))
      (cinsn 13 (set (reg/i:SI ax) (reg:SI <1>)))
      (cinsn 14 (use (reg/i:SI ax)))
      (edge-to exit (flags "FALLTHRU"))
    )
  )
  (crtl (return_rtx (reg/i:SI ax)))
)
}

int __RTL (startwith ("ira")) r2 (unsigned long i)
{
(function "r2"
  (param "i" (DECL_RTL (reg/v:DI <0> [ i ])) (DECL_RTL_INCOMING (reg:DI di [ i ])))
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 3 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cinsn 4 (set (reg/v:DI <0> [ i ]) (reg:DI di [ i ])))
      (cnote 2 NOTE_INSN_FUNCTION_BEG)
      (cinsn 8 (parallel [(set (reg:SI <1>) (plus:SI (mem:SI (and:DI (ashift:DI (zero_extend:DI (subreg:SI (reg/v:DI <0> [ i ]) 0)) (const_int 2)) (const_int 4294967292)) [1 S4 A32]) (const_int 100000))) (clobber (reg:CC flags))]))
      (cinsn 13 (set (reg/i:SI ax) (reg:SI <1>)))
      (cinsn 14 (use (reg/i:SI ax)))
      (edge-to exit (flags "FALLTHRU"))
    )
  )
  (crtl (return_rtx (reg/i:SI ax)))
)
}

int __RTL (startwith ("ira")) r3 (unsigned long i)
{
(function "r3"
  (param "i" (DECL_RTL (reg/v:DI <0> [ i ])) (DECL_RTL_INCOMING (reg:DI di [ i ])))
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 3 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cinsn 4 (set (reg/v:DI <0> [ i ]) (reg:DI di [ i ])))
      (cnote 2 NOTE_INSN_FUNCTION_BEG)
      (cinsn 8 (parallel [(set (reg:SI <1>) (plus:SI (mem:SI (and:DI (plus:DI (mult:DI (reg/v:DI <0> [ i ]) (const_int 4)) (const_int 2147483648)) (const_int 4294967295)) [1 S4 A32]) (const_int 100000))) (clobber (reg:CC flags))]))
      (cinsn 13 (set (reg/i:SI ax) (reg:SI <1>)))
      (cinsn 14 (use (reg/i:SI ax)))
      (edge-to exit (flags "FALLTHRU"))
    )
  )
  (crtl (return_rtx (reg/i:SI ax)))
)
}

long __RTL (startwith ("ira")) r4 (unsigned long i)
{
(function "r4"
  (param "i" (DECL_RTL (reg/v:DI <0> [ i ])) (DECL_RTL_INCOMING (reg:DI di [ i ])))
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 3 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cinsn 4 (set (reg/v:DI <0> [ i ]) (reg:DI di [ i ])))
      (cnote 2 NOTE_INSN_FUNCTION_BEG)
      (cinsn 8 (parallel [(set (reg:DI <1>) (plus:DI (mem:DI (and:DI (ashift:DI (reg/v:DI <0> [ i ]) (const_int 3)) (const_int 4294967288)) [1 S8 A32]) (const_int 100000))) (clobber (reg:CC flags))]))
      (cinsn 13 (set (reg/i:DI ax) (reg:DI <1>)))
      (cinsn 14 (use (reg/i:DI ax)))
      (edge-to exit (flags "FALLTHRU"))
    )
  )
  (crtl (return_rtx (reg/i:DI ax)))
)
}
