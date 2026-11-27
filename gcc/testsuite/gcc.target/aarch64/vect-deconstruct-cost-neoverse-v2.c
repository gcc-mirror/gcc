/* Extracting the lanes of an emulated gather index vector costs less than
   a full vec_to_scalar on Neoverse V2, so the Advanced SIMD loop is
   preferred over the SVE loop.  */
/* { dg-do compile } */
/* { dg-options "-Ofast -mcpu=neoverse-v2 -fdump-tree-vect-details" } */

void
vmult (double *restrict dst, const double *restrict src,
       const unsigned *restrict rowstart, const unsigned *restrict colnums,
       const double *restrict val, unsigned n)
{
  for (unsigned i = 0; i < n; ++i)
    {
      double s = src[i];
      for (unsigned j = rowstart[i]; j < rowstart[i + 1]; ++j)
	s -= val[j] * dst[colnums[j]];
      dst[i] = s;
    }
}

/* { dg-final { scan-tree-dump "loop vectorized using 16 byte vectors" "vect" } } */
/* { dg-final { scan-tree-dump-not "loop vectorized using variable length vectors" "vect" } } */
