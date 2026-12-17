/* { dg-do compile } */
/* { dg-options "-O3 -mavx512f -mfpmath=sse -mprefer-vector-width=512 --param=vect-partial-vector-usage=2 --param=min-vect-loop-bound=4 -fdump-tree-vect-details" } */

/* Verify that an unguarded AVX-512 partial-vector loop with threshold 64
   emits a runtime threshold check and versions a scalar fallback loop
   alongside the masked vector loop at -O3.  */

void
vadd_unguarded (float * __restrict dst, const float * __restrict a,
		const float * __restrict b, int n)
{
  for (int i = 0; i < n; ++i)
    dst[i] = a[i] + b[i];
}

/* { dg-final { scan-tree-dump "Profitability threshold is 64 loop iterations" "vect" } } */
/* { dg-final { scan-tree-dump-times "LOOP VECTORIZED" 1 "vect" } } */
/* { dg-final { scan-assembler-times "vaddps\[^\r\n\]*zmm\[^\r\n\]*\{%?k" 1 } } */
/* { dg-final { scan-assembler-times "\tvaddss\t" 1 } } */
/* { dg-final { scan-assembler "cmpl?\t(?:\\\$62,|\[^\r\n\]*, 62)" } } */
