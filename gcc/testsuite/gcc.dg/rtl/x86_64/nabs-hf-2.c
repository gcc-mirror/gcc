/* { dg-do compile { target { { i?86-*-* x86_64-*-* } && lp64 } } } */
/* { dg-options "-O2 -mavx512fp16 -mavx512vl -fdump-rtl-combine" } */

/* As nabs-hf-1.c, for HFmode (*nabshf2_1) and for 256-bit HF and BF
   vectors.  */

typedef _Float16 v16hf __attribute__ ((vector_size (32)));
typedef __bf16 v16bf __attribute__ ((vector_size (32)));
typedef _Float16 v8hf __attribute__ ((vector_size (16)));

_Float16 __RTL (startwith ("combine")) __attribute__ ((noipa))
h (_Float16 x, v8hf absmask, v8hf negmask)
{
(function "h"
  (param "x"
    (DECL_RTL (reg/v:HF <0> [ x ]))
    (DECL_RTL_INCOMING (reg:HF xmm0 [ x ])))
  (param "absmask"
    (DECL_RTL (reg/v:V8HF <1> [ absmask ]))
    (DECL_RTL_INCOMING (reg:V8HF xmm1 [ absmask ])))
  (param "negmask"
    (DECL_RTL (reg/v:V8HF <2> [ negmask ]))
    (DECL_RTL_INCOMING (reg:V8HF xmm2 [ negmask ])))
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 6 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cinsn 2 (set (reg/v:HF <0>) (reg:HF xmm0 [ x ])))
      (cinsn 3 (set (reg/v:V8HF <1>) (reg:V8HF xmm1 [ absmask ])))
      (cinsn 4 (set (reg/v:V8HF <2>) (reg:V8HF xmm2 [ negmask ])))
      (cnote 5 NOTE_INSN_FUNCTION_BEG)
      (cinsn 10 (parallel [(set (reg:HF <3>) (abs:HF (reg/v:HF <0>)))
                           (use (unspec:V8HF [(reg/v:V8HF <1>)]
                                  UNSPEC_ABS_MASK))
                           (clobber (reg:CC flags))]))
      (cinsn 11 (parallel [(set (reg:HF <4>) (neg:HF (reg:HF <3>)))
                           (use (unspec:V8HF [(reg/v:V8HF <2>)]
                                  UNSPEC_NEG_MASK))
                           (clobber (reg:CC flags))]))
      (cinsn 12 (set (reg/i:HF xmm0) (reg:HF <4>)))
      (cinsn 13 (use (reg/i:HF xmm0)))
      (edge-to exit (flags "FALLTHRU"))
    ) ;; block 2
  ) ;; insn-chain
  (crtl (return_rtx (reg/i:HF xmm0)))
) ;; function "h"
}

v16hf __RTL (startwith ("combine")) __attribute__ ((noipa))
h16 (v16hf x, v16hf absmask, v16hf negmask)
{
(function "h16"
  (param "x"
    (DECL_RTL (reg/v:V16HF <0> [ x ]))
    (DECL_RTL_INCOMING (reg:V16HF xmm0 [ x ])))
  (param "absmask"
    (DECL_RTL (reg/v:V16HF <1> [ absmask ]))
    (DECL_RTL_INCOMING (reg:V16HF xmm1 [ absmask ])))
  (param "negmask"
    (DECL_RTL (reg/v:V16HF <2> [ negmask ]))
    (DECL_RTL_INCOMING (reg:V16HF xmm2 [ negmask ])))
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 6 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cinsn 2 (set (reg/v:V16HF <0>) (reg:V16HF xmm0 [ x ])))
      (cinsn 3 (set (reg/v:V16HF <1>) (reg:V16HF xmm1 [ absmask ])))
      (cinsn 4 (set (reg/v:V16HF <2>) (reg:V16HF xmm2 [ negmask ])))
      (cnote 5 NOTE_INSN_FUNCTION_BEG)
      (cinsn 10 (parallel [(set (reg:V16HF <3>) (abs:V16HF (reg/v:V16HF <0>)))
                           (use (unspec:V16HF [(reg/v:V16HF <1>)]
                                  UNSPEC_ABS_MASK))]))
      (cinsn 11 (parallel [(set (reg:V16HF <4>) (neg:V16HF (reg:V16HF <3>)))
                           (use (unspec:V16HF [(reg/v:V16HF <2>)]
                                  UNSPEC_NEG_MASK))]))
      (cinsn 12 (set (reg/i:V16HF xmm0) (reg:V16HF <4>)))
      (cinsn 13 (use (reg/i:V16HF xmm0)))
      (edge-to exit (flags "FALLTHRU"))
    ) ;; block 2
  ) ;; insn-chain
  (crtl (return_rtx (reg/i:V16HF xmm0)))
) ;; function "h16"
}

v16bf __RTL (startwith ("combine")) __attribute__ ((noipa))
b16 (v16bf x, v16bf absmask, v16bf negmask)
{
(function "b16"
  (param "x"
    (DECL_RTL (reg/v:V16BF <0> [ x ]))
    (DECL_RTL_INCOMING (reg:V16BF xmm0 [ x ])))
  (param "absmask"
    (DECL_RTL (reg/v:V16BF <1> [ absmask ]))
    (DECL_RTL_INCOMING (reg:V16BF xmm1 [ absmask ])))
  (param "negmask"
    (DECL_RTL (reg/v:V16BF <2> [ negmask ]))
    (DECL_RTL_INCOMING (reg:V16BF xmm2 [ negmask ])))
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 6 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cinsn 2 (set (reg/v:V16BF <0>) (reg:V16BF xmm0 [ x ])))
      (cinsn 3 (set (reg/v:V16BF <1>) (reg:V16BF xmm1 [ absmask ])))
      (cinsn 4 (set (reg/v:V16BF <2>) (reg:V16BF xmm2 [ negmask ])))
      (cnote 5 NOTE_INSN_FUNCTION_BEG)
      (cinsn 10 (parallel [(set (reg:V16BF <3>) (abs:V16BF (reg/v:V16BF <0>)))
                           (use (unspec:V16BF [(reg/v:V16BF <1>)]
                                  UNSPEC_ABS_MASK))]))
      (cinsn 11 (parallel [(set (reg:V16BF <4>) (neg:V16BF (reg:V16BF <3>)))
                           (use (unspec:V16BF [(reg/v:V16BF <2>)]
                                  UNSPEC_NEG_MASK))]))
      (cinsn 12 (set (reg/i:V16BF xmm0) (reg:V16BF <4>)))
      (cinsn 13 (use (reg/i:V16BF xmm0)))
      (edge-to exit (flags "FALLTHRU"))
    ) ;; block 2
  ) ;; insn-chain
  (crtl (return_rtx (reg/i:V16BF xmm0)))
) ;; function "b16"
}

/* { dg-final { scan-rtl-dump-times {\(neg:(?:V16)?[HB]F \(abs:} 3 "combine" } } */
/* { dg-final { scan-assembler-times {\tvorps\t} 3 } } */
/* { dg-final { scan-assembler-not {\tv(andps|xorps|pand[dq]?|pxor[dq]?)\t} } } */
