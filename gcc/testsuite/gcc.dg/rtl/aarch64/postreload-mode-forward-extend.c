/* { dg-do compile { target aarch64*-*-* } } */
/* { dg-options "-O2 -mtune=xgene1 -fdump-rtl-postreload" } */

/* AArch64 loads of narrow integers zero-extend to 64 bits (LOAD_EXTEND_OP).
   A register that replaces such a load must keep the extension.  xgene1
   makes loads more expensive than extensions.  */

void __RTL (startwith ("ira"))
sf_to_si (void)
{
(function "sf_to_si"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cinsn 2 (set (mem:SF (reg:DI x0) [0  S4 A32]) (reg:SF v0)))
      (cinsn 3 (set (reg:SI x3) (mem:SI (reg:DI x0) [0  S4 A32])))
      (cinsn 4 (set (mem:DI (reg:DI x1) [0  S8 A64]) (reg:DI x3)))
      (edge-to exit (flags "FALLTHRU"))
    )
  )
)
}

void __RTL (startwith ("ira"))
hf_to_hi (void)
{
(function "hf_to_hi"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cinsn 2 (set (mem:HF (reg:DI x0) [0  S2 A16]) (reg:HF v1)))
      (cinsn 3 (set (reg:HI x3) (mem:HI (reg:DI x0) [0  S2 A16])))
      (cinsn 4 (set (mem:DI (reg:DI x1) [0  S8 A64]) (reg:DI x3)))
      (edge-to exit (flags "FALLTHRU"))
    )
  )
)
}

void __RTL (startwith ("ira"))
gpr_sf_to_si (void)
{
(function "gpr_sf_to_si"
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cinsn 2 (set (mem:SF (reg:DI x0) [0  S4 A32]) (reg:SF x2)))
      (cinsn 3 (set (reg:SI x3) (mem:SI (reg:DI x0) [0  S4 A32])))
      (cinsn 4 (set (mem:DI (reg:DI x1) [0  S8 A64]) (reg:DI x3)))
      (edge-to exit (flags "FALLTHRU"))
    )
  )
)
}

/* { dg-final { scan-rtl-dump {\(set \(reg:DI 3 x3\)\n\s+\(zero_extend:DI \(reg:SI 32 v0\)\)\)} "postreload" } } */
/* { dg-final { scan-rtl-dump {\(set \(reg:DI 3 x3\)\n\s+\(zero_extend:DI \(reg:HI 33 v1\)\)\)} "postreload" } } */
/* { dg-final { scan-rtl-dump {\(set \(reg:DI 3 x3\)\n\s+\(zero_extend:DI \(reg:SI 2 x2\)\)\)} "postreload" } } */
/* { dg-final { scan-assembler-not {\tldrh?\tw3} } } */
