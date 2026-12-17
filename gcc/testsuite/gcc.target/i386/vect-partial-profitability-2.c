/* { dg-do compile } */
/* { dg-options "-O2 -mavx512f -mprefer-vector-width=512 --param=vect-partial-vector-usage=2 --param=min-vect-loop-bound=4 -fdump-tree-vect-details" } */

/* Verify that under -O2 (VECT_COST_MODEL_VERY_CHEAP), an unguarded
   partial-vector loop whose profitability threshold requires a scalar loop
   copy rejects masked partial-vector versioning.  */

void
vadd_unguarded (float * __restrict dst, const float * __restrict a,
		const float * __restrict b, int n)
{
  for (int i = 0; i < n; ++i)
    dst[i] = a[i] + b[i];
}

/* { dg-final { scan-tree-dump "not vectorized: profitability check would require a scalar loop copy" "vect" } } */
/* { dg-final { scan-assembler-not "vaddps\[^\r\n\]*zmm\[^\r\n\]*\{%?k" } } */
