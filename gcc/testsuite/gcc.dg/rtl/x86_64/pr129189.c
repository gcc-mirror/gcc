/* PR target/129189 */
/* { dg-do run { target { { i?86-*-* x86_64-*-* } && lp64 } } } */
/* { dg-options "-O2 -fdump-rtl-combine" } */

/* As gcc.target/i386/pr129189-1.c, for the vector splitters: VFB in
   sse.md (V4SF, V2DF, and V8HF and V8BF, which have no *nabs<mode>2), and
   V2SF and VHBF_32_64 in mmx.md.  The GIMPLE FE has no vector ABS, and
   the tree passes fold -(-fabs (x)), so start at combine with the ABS and
   the two NEGs as expand emits them.  Combine turns them into an ABS with
   the sign mask of the negation, which must not AND with that mask.  */

typedef float v4sf __attribute__ ((vector_size (16)));
typedef double v2df __attribute__ ((vector_size (16)));
typedef _Float16 v8hf __attribute__ ((vector_size (16)));
typedef __bf16 v8bf __attribute__ ((vector_size (16)));
typedef float v2sf __attribute__ ((vector_size (8)));
typedef _Float16 v4hf __attribute__ ((vector_size (8)));
typedef __bf16 v4bf __attribute__ ((vector_size (8)));
typedef _Float16 v2hf __attribute__ ((vector_size (4)));
typedef unsigned int v4si __attribute__ ((vector_size (16)));
typedef unsigned long long v2di __attribute__ ((vector_size (16)));
typedef unsigned short v8hi __attribute__ ((vector_size (16)));
typedef unsigned int v2si __attribute__ ((vector_size (8)));
typedef unsigned short v4hi __attribute__ ((vector_size (8)));
typedef unsigned short v2hi __attribute__ ((vector_size (4)));

v4sf __RTL (startwith ("combine")) __attribute__ ((noipa))
f4 (v4sf x, v4sf absmask, v4sf negmask)
{
(function "f4"
  (param "x"
    (DECL_RTL (reg/v:V4SF <0> [ x ]))
    (DECL_RTL_INCOMING (reg:V4SF xmm0 [ x ])))
  (param "absmask"
    (DECL_RTL (reg/v:V4SF <1> [ absmask ]))
    (DECL_RTL_INCOMING (reg:V4SF xmm1 [ absmask ])))
  (param "negmask"
    (DECL_RTL (reg/v:V4SF <2> [ negmask ]))
    (DECL_RTL_INCOMING (reg:V4SF xmm2 [ negmask ])))
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 6 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cinsn 2 (set (reg/v:V4SF <0>) (reg:V4SF xmm0 [ x ])))
      (cinsn 3 (set (reg/v:V4SF <1>) (reg:V4SF xmm1 [ absmask ])))
      (cinsn 4 (set (reg/v:V4SF <2>) (reg:V4SF xmm2 [ negmask ])))
      (cnote 5 NOTE_INSN_FUNCTION_BEG)
      (cinsn 10 (parallel [(set (reg:V4SF <3>) (abs:V4SF (reg/v:V4SF <0>)))
                           (use (unspec:V4SF [(reg/v:V4SF <1>)]
                                  UNSPEC_ABS_MASK))]))
      (cinsn 11 (parallel [(set (reg:V4SF <4>) (neg:V4SF (reg:V4SF <3>)))
                           (use (unspec:V4SF [(reg/v:V4SF <2>)]
                                  UNSPEC_NEG_MASK))]))
      (cinsn 12 (parallel [(set (reg:V4SF <5>) (neg:V4SF (reg:V4SF <4>)))
                           (use (unspec:V4SF [(reg/v:V4SF <2>)]
                                  UNSPEC_NEG_MASK))]))
      (cinsn 13 (set (reg/i:V4SF xmm0) (reg:V4SF <5>)))
      (cinsn 14 (use (reg/i:V4SF xmm0)))
      (edge-to exit (flags "FALLTHRU"))
    ) ;; block 2
  ) ;; insn-chain
  (crtl (return_rtx (reg/i:V4SF xmm0)))
) ;; function "f4"
}

v2df __RTL (startwith ("combine")) __attribute__ ((noipa))
d2 (v2df x, v2df absmask, v2df negmask)
{
(function "d2"
  (param "x"
    (DECL_RTL (reg/v:V2DF <0> [ x ]))
    (DECL_RTL_INCOMING (reg:V2DF xmm0 [ x ])))
  (param "absmask"
    (DECL_RTL (reg/v:V2DF <1> [ absmask ]))
    (DECL_RTL_INCOMING (reg:V2DF xmm1 [ absmask ])))
  (param "negmask"
    (DECL_RTL (reg/v:V2DF <2> [ negmask ]))
    (DECL_RTL_INCOMING (reg:V2DF xmm2 [ negmask ])))
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 6 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cinsn 2 (set (reg/v:V2DF <0>) (reg:V2DF xmm0 [ x ])))
      (cinsn 3 (set (reg/v:V2DF <1>) (reg:V2DF xmm1 [ absmask ])))
      (cinsn 4 (set (reg/v:V2DF <2>) (reg:V2DF xmm2 [ negmask ])))
      (cnote 5 NOTE_INSN_FUNCTION_BEG)
      (cinsn 10 (parallel [(set (reg:V2DF <3>) (abs:V2DF (reg/v:V2DF <0>)))
                           (use (unspec:V2DF [(reg/v:V2DF <1>)]
                                  UNSPEC_ABS_MASK))]))
      (cinsn 11 (parallel [(set (reg:V2DF <4>) (neg:V2DF (reg:V2DF <3>)))
                           (use (unspec:V2DF [(reg/v:V2DF <2>)]
                                  UNSPEC_NEG_MASK))]))
      (cinsn 12 (parallel [(set (reg:V2DF <5>) (neg:V2DF (reg:V2DF <4>)))
                           (use (unspec:V2DF [(reg/v:V2DF <2>)]
                                  UNSPEC_NEG_MASK))]))
      (cinsn 13 (set (reg/i:V2DF xmm0) (reg:V2DF <5>)))
      (cinsn 14 (use (reg/i:V2DF xmm0)))
      (edge-to exit (flags "FALLTHRU"))
    ) ;; block 2
  ) ;; insn-chain
  (crtl (return_rtx (reg/i:V2DF xmm0)))
) ;; function "d2"
}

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
      (cinsn 12 (parallel [(set (reg:V8HF <5>) (neg:V8HF (reg:V8HF <4>)))
                           (use (unspec:V8HF [(reg/v:V8HF <2>)]
                                  UNSPEC_NEG_MASK))]))
      (cinsn 13 (set (reg/i:V8HF xmm0) (reg:V8HF <5>)))
      (cinsn 14 (use (reg/i:V8HF xmm0)))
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
      (cinsn 12 (parallel [(set (reg:V8BF <5>) (neg:V8BF (reg:V8BF <4>)))
                           (use (unspec:V8BF [(reg/v:V8BF <2>)]
                                  UNSPEC_NEG_MASK))]))
      (cinsn 13 (set (reg/i:V8BF xmm0) (reg:V8BF <5>)))
      (cinsn 14 (use (reg/i:V8BF xmm0)))
      (edge-to exit (flags "FALLTHRU"))
    ) ;; block 2
  ) ;; insn-chain
  (crtl (return_rtx (reg/i:V8BF xmm0)))
) ;; function "b8"
}

v2sf __RTL (startwith ("combine")) __attribute__ ((noipa))
f2 (v2sf x, v2sf absmask, v2sf negmask)
{
(function "f2"
  (param "x"
    (DECL_RTL (reg/v:V2SF <0> [ x ]))
    (DECL_RTL_INCOMING (reg:V2SF xmm0 [ x ])))
  (param "absmask"
    (DECL_RTL (reg/v:V2SF <1> [ absmask ]))
    (DECL_RTL_INCOMING (reg:V2SF xmm1 [ absmask ])))
  (param "negmask"
    (DECL_RTL (reg/v:V2SF <2> [ negmask ]))
    (DECL_RTL_INCOMING (reg:V2SF xmm2 [ negmask ])))
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 6 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cinsn 2 (set (reg/v:V2SF <0>) (reg:V2SF xmm0 [ x ])))
      (cinsn 3 (set (reg/v:V2SF <1>) (reg:V2SF xmm1 [ absmask ])))
      (cinsn 4 (set (reg/v:V2SF <2>) (reg:V2SF xmm2 [ negmask ])))
      (cnote 5 NOTE_INSN_FUNCTION_BEG)
      (cinsn 10 (parallel [(set (reg:V2SF <3>) (abs:V2SF (reg/v:V2SF <0>)))
                           (use (unspec:V2SF [(reg/v:V2SF <1>)]
                                  UNSPEC_ABS_MASK))]))
      (cinsn 11 (parallel [(set (reg:V2SF <4>) (neg:V2SF (reg:V2SF <3>)))
                           (use (unspec:V2SF [(reg/v:V2SF <2>)]
                                  UNSPEC_NEG_MASK))]))
      (cinsn 12 (parallel [(set (reg:V2SF <5>) (neg:V2SF (reg:V2SF <4>)))
                           (use (unspec:V2SF [(reg/v:V2SF <2>)]
                                  UNSPEC_NEG_MASK))]))
      (cinsn 13 (set (reg/i:V2SF xmm0) (reg:V2SF <5>)))
      (cinsn 14 (use (reg/i:V2SF xmm0)))
      (edge-to exit (flags "FALLTHRU"))
    ) ;; block 2
  ) ;; insn-chain
  (crtl (return_rtx (reg/i:V2SF xmm0)))
) ;; function "f2"
}

v4hf __RTL (startwith ("combine")) __attribute__ ((noipa))
h4 (v4hf x, v4hf absmask, v4hf negmask)
{
(function "h4"
  (param "x"
    (DECL_RTL (reg/v:V4HF <0> [ x ]))
    (DECL_RTL_INCOMING (reg:V4HF xmm0 [ x ])))
  (param "absmask"
    (DECL_RTL (reg/v:V4HF <1> [ absmask ]))
    (DECL_RTL_INCOMING (reg:V4HF xmm1 [ absmask ])))
  (param "negmask"
    (DECL_RTL (reg/v:V4HF <2> [ negmask ]))
    (DECL_RTL_INCOMING (reg:V4HF xmm2 [ negmask ])))
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 6 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cinsn 2 (set (reg/v:V4HF <0>) (reg:V4HF xmm0 [ x ])))
      (cinsn 3 (set (reg/v:V4HF <1>) (reg:V4HF xmm1 [ absmask ])))
      (cinsn 4 (set (reg/v:V4HF <2>) (reg:V4HF xmm2 [ negmask ])))
      (cnote 5 NOTE_INSN_FUNCTION_BEG)
      (cinsn 10 (parallel [(set (reg:V4HF <3>) (abs:V4HF (reg/v:V4HF <0>)))
                           (use (unspec:V4HF [(reg/v:V4HF <1>)]
                                  UNSPEC_ABS_MASK))]))
      (cinsn 11 (parallel [(set (reg:V4HF <4>) (neg:V4HF (reg:V4HF <3>)))
                           (use (unspec:V4HF [(reg/v:V4HF <2>)]
                                  UNSPEC_NEG_MASK))]))
      (cinsn 12 (parallel [(set (reg:V4HF <5>) (neg:V4HF (reg:V4HF <4>)))
                           (use (unspec:V4HF [(reg/v:V4HF <2>)]
                                  UNSPEC_NEG_MASK))]))
      (cinsn 13 (set (reg/i:V4HF xmm0) (reg:V4HF <5>)))
      (cinsn 14 (use (reg/i:V4HF xmm0)))
      (edge-to exit (flags "FALLTHRU"))
    ) ;; block 2
  ) ;; insn-chain
  (crtl (return_rtx (reg/i:V4HF xmm0)))
) ;; function "h4"
}

v4bf __RTL (startwith ("combine")) __attribute__ ((noipa))
b4 (v4bf x, v4bf absmask, v4bf negmask)
{
(function "b4"
  (param "x"
    (DECL_RTL (reg/v:V4BF <0> [ x ]))
    (DECL_RTL_INCOMING (reg:V4BF xmm0 [ x ])))
  (param "absmask"
    (DECL_RTL (reg/v:V4BF <1> [ absmask ]))
    (DECL_RTL_INCOMING (reg:V4BF xmm1 [ absmask ])))
  (param "negmask"
    (DECL_RTL (reg/v:V4BF <2> [ negmask ]))
    (DECL_RTL_INCOMING (reg:V4BF xmm2 [ negmask ])))
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 6 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cinsn 2 (set (reg/v:V4BF <0>) (reg:V4BF xmm0 [ x ])))
      (cinsn 3 (set (reg/v:V4BF <1>) (reg:V4BF xmm1 [ absmask ])))
      (cinsn 4 (set (reg/v:V4BF <2>) (reg:V4BF xmm2 [ negmask ])))
      (cnote 5 NOTE_INSN_FUNCTION_BEG)
      (cinsn 10 (parallel [(set (reg:V4BF <3>) (abs:V4BF (reg/v:V4BF <0>)))
                           (use (unspec:V4BF [(reg/v:V4BF <1>)]
                                  UNSPEC_ABS_MASK))]))
      (cinsn 11 (parallel [(set (reg:V4BF <4>) (neg:V4BF (reg:V4BF <3>)))
                           (use (unspec:V4BF [(reg/v:V4BF <2>)]
                                  UNSPEC_NEG_MASK))]))
      (cinsn 12 (parallel [(set (reg:V4BF <5>) (neg:V4BF (reg:V4BF <4>)))
                           (use (unspec:V4BF [(reg/v:V4BF <2>)]
                                  UNSPEC_NEG_MASK))]))
      (cinsn 13 (set (reg/i:V4BF xmm0) (reg:V4BF <5>)))
      (cinsn 14 (use (reg/i:V4BF xmm0)))
      (edge-to exit (flags "FALLTHRU"))
    ) ;; block 2
  ) ;; insn-chain
  (crtl (return_rtx (reg/i:V4BF xmm0)))
) ;; function "b4"
}

v2hf __RTL (startwith ("combine")) __attribute__ ((noipa))
h2 (v2hf x, v2hf absmask, v2hf negmask)
{
(function "h2"
  (param "x"
    (DECL_RTL (reg/v:V2HF <0> [ x ]))
    (DECL_RTL_INCOMING (reg:V2HF xmm0 [ x ])))
  (param "absmask"
    (DECL_RTL (reg/v:V2HF <1> [ absmask ]))
    (DECL_RTL_INCOMING (reg:V2HF xmm1 [ absmask ])))
  (param "negmask"
    (DECL_RTL (reg/v:V2HF <2> [ negmask ]))
    (DECL_RTL_INCOMING (reg:V2HF xmm2 [ negmask ])))
  (insn-chain
    (block 2
      (edge-from entry (flags "FALLTHRU"))
      (cnote 6 [bb 2] NOTE_INSN_BASIC_BLOCK)
      (cinsn 2 (set (reg/v:V2HF <0>) (reg:V2HF xmm0 [ x ])))
      (cinsn 3 (set (reg/v:V2HF <1>) (reg:V2HF xmm1 [ absmask ])))
      (cinsn 4 (set (reg/v:V2HF <2>) (reg:V2HF xmm2 [ negmask ])))
      (cnote 5 NOTE_INSN_FUNCTION_BEG)
      (cinsn 10 (parallel [(set (reg:V2HF <3>) (abs:V2HF (reg/v:V2HF <0>)))
                           (use (unspec:V2HF [(reg/v:V2HF <1>)]
                                  UNSPEC_ABS_MASK))]))
      (cinsn 11 (parallel [(set (reg:V2HF <4>) (neg:V2HF (reg:V2HF <3>)))
                           (use (unspec:V2HF [(reg/v:V2HF <2>)]
                                  UNSPEC_NEG_MASK))]))
      (cinsn 12 (parallel [(set (reg:V2HF <5>) (neg:V2HF (reg:V2HF <4>)))
                           (use (unspec:V2HF [(reg/v:V2HF <2>)]
                                  UNSPEC_NEG_MASK))]))
      (cinsn 13 (set (reg/i:V2HF xmm0) (reg:V2HF <5>)))
      (cinsn 14 (use (reg/i:V2HF xmm0)))
      (edge-to exit (flags "FALLTHRU"))
    ) ;; block 2
  ) ;; insn-chain
  (crtl (return_rtx (reg/i:V2HF xmm0)))
) ;; function "h2"
}

#define CHECK(T, IT, N, ABSMASK, NEGMASK)				\
  do								\
    {								\
      T x, r;							\
      IT absmask, negmask;					\
      for (unsigned i = 0; i < sizeof (T) / sizeof (x[0]); i++)	\
	{							\
	  x[i] = (i & 1) ? 3.5 : -2.5;				\
	  absmask[i] = ABSMASK;					\
	  negmask[i] = NEGMASK;					\
	}							\
      r = N (x, (T) absmask, (T) negmask);			\
      for (unsigned i = 0; i < sizeof (T) / sizeof (x[0]); i++)	\
	if (r[i] != ((i & 1) ? 3.5 : 2.5))			\
	  __builtin_abort ();					\
    }								\
  while (0)

int
main (void)
{
  CHECK (v4sf, v4si, f4, 0x7fffffff, 0x80000000);
  CHECK (v2df, v2di, d2, 0x7fffffffffffffffULL, 0x8000000000000000ULL);
  CHECK (v8hf, v8hi, h8, 0x7fff, 0x8000);
  CHECK (v8bf, v8hi, b8, 0x7fff, 0x8000);
  CHECK (v2sf, v2si, f2, 0x7fffffff, 0x80000000);
  CHECK (v4hf, v4hi, h4, 0x7fff, 0x8000);
  CHECK (v4bf, v4hi, b4, 0x7fff, 0x8000);
  CHECK (v2hf, v2hi, h2, 0x7fff, 0x8000);
  return 0;
}

/* { dg-final { scan-rtl-dump-not "\\(neg:V" "combine" } } */
/* { dg-final { scan-rtl-dump-times "UNSPEC_NEG_MASK" 8 "combine" } } */
