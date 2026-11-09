/* { dg-do compile { target { { i?86-*-* x86_64-*-* } && lp64 } } } */
/* { dg-additional-options "-O2 -fno-trapping-math -march=x86-64 -mtune=generic -fdump-rtl-ce2" } */

/* The UNSPEC_SSE_MOVCC in the then block is a max formed by combine.
   ce2 must cost it as one insn, not as and, andnot and or.  */
double __RTL (startwith ("ce2"))
f (double a, double b, double x, double y, double c)
{
(function "f"
  (param "a" (DECL_RTL (reg/v:DF <0> [ a ])) (DECL_RTL_INCOMING (reg:DF xmm0 [ a ])))
  (param "b" (DECL_RTL (reg/v:DF <1> [ b ])) (DECL_RTL_INCOMING (reg:DF xmm1 [ b ])))
  (param "x" (DECL_RTL (reg/v:DF <2> [ x ])) (DECL_RTL_INCOMING (reg:DF xmm2 [ x ])))
  (param "y" (DECL_RTL (reg/v:DF <3> [ y ])) (DECL_RTL_INCOMING (reg:DF xmm3 [ y ])))
  (param "c" (DECL_RTL (reg/v:DF <4> [ c ])) (DECL_RTL_INCOMING (reg:DF xmm4 [ c ])))
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 1 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cinsn 2 (set (reg/v:DF <0>) (reg:DF xmm0)))
      (cinsn 3 (set (reg/v:DF <1>) (reg:DF xmm1)))
      (cinsn 4 (set (reg/v:DF <2>) (reg:DF xmm2)))
      (cinsn 5 (set (reg/v:DF <3>) (reg:DF xmm3)))
      (cinsn 6 (set (reg/v:DF <4>) (reg:DF xmm4)))
      (cnote 7 NOTE_INSN_FUNCTION_BEG)
      (cinsn 8 (set (reg:DF <5>) (reg/v:DF <4>)))
      (cinsn 9 (set (reg:CCFP flags)
		    (compare:CCFP (reg/v:DF <3>) (reg/v:DF <2>))))
      (cjump_insn 10 (set (pc)
		    (if_then_else (unle (reg:CCFP flags) (const_int 0))
			(label_ref 20)
			(pc))))
      (edge-to 3 (flags "FALLTHRU"))
      (edge-to 4)
    )
    (block 3
      (edge-from 2 (flags "FALLTHRU"))
      (cnote 11 [bb 3] NOTE_INSN_BASIC_BLOCK)
      (cinsn 12 (set (reg:DF <5>)
		     (unspec:DF [(reg/v:DF <0>) (reg/v:DF <1>)
				 (lt:DF (reg/v:DF <0>) (reg/v:DF <1>))]
				UNSPEC_SSE_MOVCC)))
      (edge-to 4 (flags "FALLTHRU"))
    )
    (block 4
      (edge-from 2)
      (edge-from 3 (flags "FALLTHRU"))
      (clabel 20 2)
      (cnote 21 [bb 4] NOTE_INSN_BASIC_BLOCK)
      (cinsn 22 (set (reg/i:DF xmm0) (reg:DF <5>)))
      (cinsn 23 (use (reg/i:DF xmm0)))
      (edge-to exit (flags "FALLTHRU"))
    )
  )
  (crtl (return_rtx (reg/i:DF xmm0)))
)
}

/* { dg-final { scan-rtl-dump "Conversion succeeded" "ce2" } } */
/* { dg-final { scan-assembler "maxsd" } } */
