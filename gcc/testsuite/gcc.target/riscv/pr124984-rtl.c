/* { dg-do compile } */
/* { dg-options "-O2 -march=rv64gc_xtheadmemidx -mabi=lp64d" } */
/* { dg-skip-if "" { *-*-* } { "-O0" "-Og" "-flto" } } */

void __RTL (startwith ("ira"))
store_regfirst (void)
{
  (function "store_regfirst"
    (insn-chain
      (block 2
        (edge-from entry (flags "FALLTHRU"))
        (cnote 3 [bb 2] NOTE_INSN_BASIC_BLOCK)
        (insn 4 (set (mem:SI
                      (plus:DI (reg:DI a0)
                        (mult:DI (zero_extend:DI (reg:SI a1))
                          (const_int 4))) [0 S4 A32])
                    (reg:SI a2)))
        (edge-to exit (flags "FALLTHRU"))
      )
    )
  )
}

void __RTL (startwith ("ira"))
store_multfirst (void)
{
  (function "store_multfirst"
    (insn-chain
      (block 2
        (edge-from entry (flags "FALLTHRU"))
        (cnote 3 [bb 2] NOTE_INSN_BASIC_BLOCK)
        (insn 4 (set (mem:SI
                      (plus:DI (mult:DI (zero_extend:DI (reg:SI a1))
                          (const_int 4))
                        (reg:DI a0)) [0 S4 A32])
                    (reg:SI a2)))
        (edge-to exit (flags "FALLTHRU"))
      )
    )
  )
}

/* { dg-final { scan-assembler-times "th\\.surw" 2 } } */
