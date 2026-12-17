/* { dg-do run { target avx512f } } */
/* { dg-options "-O3 -mavx512f -mprefer-vector-width=512 --param=vect-partial-vector-usage=2 --param=min-vect-loop-bound=4" } */

/* Verify runtime correctness of profitability versioning for a masked
   AVX-512 partial-vector loop (threshold = 64) across iteration counts
   below, at, and above the profitability threshold.  */

#include "avx512f-check.h"

__attribute__ ((noipa))
static void
vadd_f32 (float * __restrict dst, const float * __restrict a,
	  const float * __restrict b, int n)
{
  for (int i = 0; i < n; ++i)
    dst[i] = a[i] + b[i];
}

static void
avx512f_test (void)
{
  static const int sizes[] = { 0, 1, 4, 15, 16, 63, 64, 65, 128, 131 };
  float a[160], b[160], dst[160];

  for (int i = 0; i < 160; ++i)
    {
      a[i] = (float) i * 1.5f;
      b[i] = (float) (160 - i) * 0.25f;
    }

  for (unsigned s = 0; s < sizeof (sizes) / sizeof (sizes[0]); ++s)
    {
      int n = sizes[s];
      for (int i = 0; i < 160; ++i)
	dst[i] = -1.0f;
      vadd_f32 (dst, a, b, n);
      for (int i = 0; i < n; ++i)
	if (dst[i] != a[i] + b[i])
	  abort ();
      for (int i = n; i < 160; ++i)
	if (dst[i] != -1.0f)
	  abort ();
    }
}
