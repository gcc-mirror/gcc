/* { dg-do compile } */
/* { dg-options "-O3 -march=rv64gcv -mabi=lp64d -mrvv-max-lmul=dynamic --param=min-vect-loop-bound=2 -fdump-tree-vect-details" } */

/* Verify that a partial-vector RVV main loop without epilogue peeling emits
   a runtime profitability guard and scalar fallback when the profitability
   threshold meets or exceeds VF (in-order FP reduction).  */

void
ssm_conv_f32 (const float *s, const float *c, float *x,
	      int ir, int nc, int ncs)
{
  for (int i1 = 0; i1 < ir; ++i1)
    {
      float sumf = 0.0f;
      for (int i0 = 0; i0 < nc; ++i0)
	sumf += s[i0 + i1 * ncs] * c[i0 + i1 * nc];
      x[i1] = sumf;
    }
}

/* { dg-final { scan-tree-dump "Profitability threshold is" "vect" } } */
/* { dg-final { scan-tree-dump "LOOP VECTORIZED" "vect" } } */
/* { dg-final { scan-assembler {\tvfredosum\.vs\t} } } */
/* { dg-final { scan-assembler {\t(?:fmadd|fadd)\.s\t} } } */
