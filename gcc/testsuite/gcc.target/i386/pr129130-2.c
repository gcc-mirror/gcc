/* PR tree-optimization/129130 */
/* { dg-do compile } */
/* { dg-options "-O3 -mavx512f -mprefer-vector-width=512 --param vect-partial-vector-usage=2 -fdump-tree-vect-details" } */

/* Verify that get_load_store_type keeps overrun_p cleared (no gap peeling)
   for unmasked full-vector loops across all four cases, disables partial
   vectors for case1_omit, case2_half, and case3_align, and preserves partial
   vectors (4 .MASK_LOAD calls) for case4_align_safe where step alignment
   protects the trailing gap.  */

void
case1_omit (const double * __restrict src, double * __restrict dst, int n)
{
  for (int i = 0; i < n; ++i)
    dst[i] = src[i * 16 + 0] + src[i * 16 + 1] + src[i * 16 + 2]
	   + src[i * 16 + 3] + src[i * 16 + 4] + src[i * 16 + 5]
	   + src[i * 16 + 6] + src[i * 16 + 7];
}

void
case2_half (const double * __restrict src, double * __restrict dst, int n)
{
  for (int i = 0; i < n; ++i)
    dst[i] = src[i * 8 + 1] + src[i * 8 + 2]
	   + src[i * 8 + 3] + src[i * 8 + 4];
}

void
case3_align (const double * __restrict src_in, double * __restrict dst, int n)
{
  const double *src = (const double *) __builtin_assume_aligned (src_in, 64);
  for (int i = 0; i < n; ++i)
    dst[i] = src[i * 3 + 0] + src[i * 3 + 1];
}

void
case4_align_safe (const double * __restrict src_in, double * __restrict dst,
		  int n)
{
  const double *src = (const double *) __builtin_assume_aligned (src_in, 64);
  for (int i = 0; i < n; ++i)
    dst[i] = src[i * 4 + 0] + src[i * 4 + 1] + src[i * 4 + 2];
}

/* { dg-final { scan-tree-dump "can't operate on partial vectors because only unmasked loads handle access shortening required because of gaps at the end of the access" "vect" } } */
/* { dg-final { scan-tree-dump "can't operate on partial vectors because alignment does not protect trailing gaps on partial iterations" "vect" } } */
/* { dg-final { scan-tree-dump-not "Data access with gaps requires scalar epilogue loop" "vect" } } */
/* { dg-final { scan-tree-dump-times "vectorized 1 loops in function" 4 "vect" } } */
/* { dg-final { scan-tree-dump-times "add new stmt: \[^\n\]* = \\.MASK_LOAD \\(" 4 "vect" } } */
