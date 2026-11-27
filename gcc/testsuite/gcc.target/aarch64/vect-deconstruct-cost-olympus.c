/* The lanes of an emulated gather index vector are cheap to extract on
   Olympus, so the Advanced SIMD epilogue is still vectorized.  */
/* { dg-do compile } */
/* { dg-options "-Ofast -mcpu=olympus -fdump-tree-vect-details" } */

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

/* { dg-final { scan-tree-dump "epilogue loop vectorized using 8 byte vectors" "vect" } } */
