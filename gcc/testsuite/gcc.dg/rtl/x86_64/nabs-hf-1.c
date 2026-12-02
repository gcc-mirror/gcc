/* { dg-do run { target { { i?86-*-* x86_64-*-* } && lp64 } } } */
/* { dg-options "-O2 -mno-avx -save-temps -fdump-rtl-combine" } */

/* An ABS followed by a NEG combines into *nabs<mode>2, which is a single
   OR with the sign mask, for the HF and BF vector modes too.  Start at
   combine: the tree passes turn -fabs (x) into a COPYSIGN.  */

typedef _Float16 v8hf __attribute__ ((vector_size (16)));
typedef __bf16 v8bf __attribute__ ((vector_size (16)));
typedef unsigned short v8hi __attribute__ ((vector_size (16)));

v8hf __RTL (startwith ("combine")) __attribute__ ((noipa))
h8 (v8hf x, v8hf absmask, v8hf negmask)
{
(function "h8"
  (param "x"
    (DECL_RTL (reg/v:V8HF <0> [ x ]))
    (DECL_RTL_INCOMING (reg:V8HF xmm0 [ x ])))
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
      (cinsn 2 (set (reg/v:V8HF <0>) (reg:V8HF xmm0 [ x ])))
      (cinsn 3 (set (reg/v:V8HF <1>) (reg:V8HF xmm1 [ absmask ])))
      (cinsn 4 (set (reg/v:V8HF <2>) (reg:V8HF xmm2 [ negmask ])))
      (cnote 5 NOTE_INSN_FUNCTION_BEG)
      (cinsn 10 (parallel [(set (reg:V8HF <3>) (abs:V8HF (reg/v:V8HF <0>)))
                           (use (unspec:V8HF [(reg/v:V8HF <1>)]
                                  UNSPEC_ABS_MASK))]))
      (cinsn 11 (parallel [(set (reg:V8HF <4>) (neg:V8HF (reg:V8HF <3>)))
                           (use (unspec:V8HF [(reg/v:V8HF <2>)]
                                  UNSPEC_NEG_MASK))]))
      (cinsn 12 (set (reg/i:V8HF xmm0) (reg:V8HF <4>)))
      (cinsn 13 (use (reg/i:V8HF xmm0)))
      (edge-to exit (flags "FALLTHRU"))
    ) ;; block 2
  ) ;; insn-chain
  (crtl (return_rtx (reg/i:V8HF xmm0)))
) ;; function "h8"
}

v8bf __RTL (startwith ("combine")) __attribute__ ((noipa))
b8 (v8bf x, v8bf absmask, v8bf negmask)
{
(function "b8"
  (param "x"
    (DECL_RTL (reg/v:V8BF <0> [ x ]))
    (DECL_RTL_INCOMING (reg:V8BF xmm0 [ x ])))
  (param "absmask"
    (DECL_RTL (reg/v:V8BF <1> [ absmask ]))
    (DECL_RTL_INCOMING (reg:V8BF xmm1 [ absmask ])))
  (param "negmask"
    (DECL_RTL (reg/v:V8BF <2> [ negmask ]))
    (DECL_RTL_INCOMING (reg:V8BF xmm2 [ negmask ])))
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 6 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cinsn 2 (set (reg/v:V8BF <0>) (reg:V8BF xmm0 [ x ])))
      (cinsn 3 (set (reg/v:V8BF <1>) (reg:V8BF xmm1 [ absmask ])))
      (cinsn 4 (set (reg/v:V8BF <2>) (reg:V8BF xmm2 [ negmask ])))
      (cnote 5 NOTE_INSN_FUNCTION_BEG)
      (cinsn 10 (parallel [(set (reg:V8BF <3>) (abs:V8BF (reg/v:V8BF <0>)))
                           (use (unspec:V8BF [(reg/v:V8BF <1>)]
                                  UNSPEC_ABS_MASK))]))
      (cinsn 11 (parallel [(set (reg:V8BF <4>) (neg:V8BF (reg:V8BF <3>)))
                           (use (unspec:V8BF [(reg/v:V8BF <2>)]
                                  UNSPEC_NEG_MASK))]))
      (cinsn 12 (set (reg/i:V8BF xmm0) (reg:V8BF <4>)))
      (cinsn 13 (use (reg/i:V8BF xmm0)))
      (edge-to exit (flags "FALLTHRU"))
    ) ;; block 2
  ) ;; insn-chain
  (crtl (return_rtx (reg/i:V8BF xmm0)))
) ;; function "b8"
}

#define CHECK(T, N)						\
  do								\
    {								\
      T x, r;							\
      v8hi absmask, negmask;					\
      for (unsigned i = 0; i < 8; i++)				\
	{							\
	  x[i] = (i & 1) ? 3.5 : -2.5;				\
	  absmask[i] = 0x7fff;					\
	  negmask[i] = 0x8000;					\
	}							\
      r = N (x, (T) absmask, (T) negmask);			\
      for (unsigned i = 0; i < 8; i++)				\
	if (r[i] != ((i & 1) ? -3.5 : -2.5))			\
	  __builtin_abort ();					\
    }								\
  while (0)

int
main (void)
{
  CHECK (v8hf, h8);
  CHECK (v8bf, b8);
  return 0;
}

/* { dg-final { scan-rtl-dump-times {\(neg:V8[HB]F \(abs:V8[HB]F} 2 "combine" } } */
/* { dg-final { scan-assembler-times {\torps\t} 2 } } */
/* { dg-final { scan-assembler-not {\t(andps|xorps|pand|pxor)\t} } } */
