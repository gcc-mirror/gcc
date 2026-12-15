/* PR target/129559 */
/* { dg-do run { target avx2_runtime } } */
/* { dg-options "-O2 -mavx2" } */

#include <immintrin.h>

__attribute__((noipa)) void
f (const void *a, const void *b, void *out)
{
  __m256i x = _mm256_loadu_si256 ((const __m256i *) a);
  __m256i y = _mm256_loadu_si256 ((const __m256i *) b);
  _mm256_storeu_si256 ((__m256i *) out,
		       _mm256_permute2x128_si256 (x, y, 0x32));
}

_Alignas (32) unsigned char buf[64];

int
main (void)
{
  unsigned char out[32];
  for (int i = 0; i < 64; i++)
    buf[i] = i;
  f (buf, buf + 16, out);
  for (int i = 0; i < 32; i++)
    if (out[i] != 16 + i)
      __builtin_abort ();
  return 0;
}
