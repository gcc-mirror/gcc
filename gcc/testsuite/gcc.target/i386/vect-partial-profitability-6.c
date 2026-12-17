/* { dg-do compile } */
/* { dg-options "-O3 -mavx512f -mfpmath=sse -mtune=generic -mprefer-vector-width=512 --param=vect-partial-vector-usage=2 --param=min-vect-loop-bound=4 -fdump-tree-vect-details" } */

/* Verify that a partial-vector main loop that already requires epilogue
   peeling for gaps (vect_epilog_peeling_bound != 0) skips redundant
   profitability versioning and instead enforces the profitability threshold
   through the single existing scalar epilogue loop.  */

void
gaps_partial (float * __restrict dst, const float * __restrict a, int n)
{
  for (int i = 0; i < n; ++i)
    dst[i] = a[2 * i] + 1.0f;
}

/* { dg-final { scan-tree-dump "Profitability threshold is 64 loop iterations" "vect" } } */
/* { dg-final { scan-tree-dump-times "LOOP VECTORIZED" 1 "vect" } } */
/* { dg-final { scan-assembler-times "vaddps\[^\r\n\]*zmm\[^\r\n\]*\{%?k" 1 } } */
/* { dg-final { scan-assembler-times "\tvaddss\t" 1 } } */
/* { dg-final { scan-assembler "cmpl?\t(?:\\\$62,|\[^\r\n\]*, 62)" } } */
