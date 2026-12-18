/* { dg-do compile } */
/* { dg-options "-O3 -msve-vector-bits=512 -fdump-tree-vect-details" } */

/* PR tree-optimization/129130: Verify that alignment-based gap exemption in
   get_load_store_type disables partial vectors when per-iteration step
   alignment does not protect trailing gaps (case3_align: 64B-aligned,
   step=24B, step_alignment=8B, gap=1), while still allowing partial vectors
   when per-iteration step alignment does protect trailing gaps
   (case4_align_safe: 64B-aligned, step=32B, step_alignment=32B, gap=1).  */

__attribute__((noipa)) void
case3_align (const double * __restrict src_in, double * __restrict dst, int n)
{
  const double *src = (const double *) __builtin_assume_aligned (src_in, 64);
  for (int i = 0; i < n; ++i)
    dst[i] = src[i * 3 + 0] + src[i * 3 + 1];
}

__attribute__((noipa)) void
case4_align_safe (const double * __restrict src_in, double * __restrict dst,
		  int n)
{
  const double *src = (const double *) __builtin_assume_aligned (src_in, 64);
  for (int i = 0; i < n; ++i)
    dst[i] = src[i * 4 + 0] + src[i * 4 + 1] + src[i * 4 + 2];
}

/* { dg-final { scan-tree-dump "can't operate on partial vectors because alignment does not protect trailing gaps on partial iterations" "vect" } } */
/* { dg-final { scan-tree-dump-times "add new stmt: \[^\n\]* = \\.MASK_LOAD_LANES" 1 "vect" } } */
/* { dg-final { scan-assembler-times {\tld4d\t} 1 } } */
/* { dg-final { scan-assembler-times {\twhilelo\t} 2 } } */
