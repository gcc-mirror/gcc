/* { dg-do compile { target riscv_v } } */
/* { dg-options "-O3 -fvect-cost-model=dynamic -mrvv-vector-bits=scalable" } */
/* { dg-skip-if "other LMUL cap" { *-*-* } { "-mrvv-max-lmul=*" } { "-mrvv-max-lmul=m2" } } */

void
add (unsigned int *restrict dst, const unsigned int *src, unsigned int n)
{
  for (unsigned int i = 0; i < n; ++i)
    dst[i] += src[i];
}

/* { dg-final { scan-assembler {vsetvli\s+[^\n]*,e32,m2,} } } */
