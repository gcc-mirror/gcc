/* { dg-do compile } */
/* { dg-options "-O3 -mavx512f -mfpmath=sse -mprefer-vector-width=512 --param=vect-partial-vector-usage=2 --param=min-vect-loop-bound=4 -fdump-tree-vect-details" } */

/* Verify that when a partial-vector loop already requires alias versioning
   (LOOP_REQUIRES_VERSIONING_FOR_ALIAS), profitability checks share the
   existing versioning path and emit only one scalar fallback loop.  */

void
vadd_alias (float *dst, const float *a, const float *b, int n)
{
  for (int i = 0; i < n; ++i)
    dst[i] = a[i] + b[i];
}

/* { dg-final { scan-tree-dump-times "loop versioned for vectorization because of possible aliasing" 1 "vect" } } */
/* { dg-final { scan-tree-dump-times "LOOP VECTORIZED" 1 "vect" } } */
/* { dg-final { scan-assembler-times "vaddps\[^\r\n\]*zmm\[^\r\n\]*\{%?k" 1 } } */
/* { dg-final { scan-assembler-times "\tvaddss\t" 1 } } */
