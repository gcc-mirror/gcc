/* { dg-do compile { target riscv_v } } */
/* { dg-options "-O3 -fvect-cost-model=dynamic -mrvv-vector-bits=scalable" } */
/* { dg-skip-if "other LMUL cap" { *-*-* } { "-mrvv-max-lmul=*" } { "-mrvv-max-lmul=m2" } } */

/* A byte-to-word conversion can use m4 with conv-dynamic.  Check that
   the default limit applies to the wider elements.  */
void
widen (int *restrict dst, const signed char *src, unsigned n)
{
  for (unsigned i = 0; i < n; ++i)
    dst[i] = src[i];
}

/* { dg-final { scan-assembler {e32,m2,} } } */
/* { dg-final { scan-assembler-not {e32,m[48],} } } */
