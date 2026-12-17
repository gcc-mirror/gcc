/* { dg-do compile } */
/* { dg-options "-O2 -msse2 -mno-avx -fdump-tree-vect-details" } */

/* Non-regression guard for default -O2 SSE2 loops whose iteration count is
   a known multiple of VF (epilog_peeling == false and th == VF): because
   profitability versioning is gated on LOOP_VINFO_USING_PARTIAL_VECTORS_P,
   ordinary full-vector -O2 SSE2 loops must remain vectorized.  */

void
sse2_mult16 (float * __restrict dst, const float * __restrict a,
	     const float * __restrict b, unsigned len)
{
  unsigned n = len & ~15u;
  for (unsigned i = 0; i < n; ++i)
    dst[i] = a[i] + b[i];
}

/* { dg-final { scan-tree-dump-times "LOOP VECTORIZED" 1 "vect" } } */
/* { dg-final { scan-assembler {\taddps\t} } } */
