#include "avx10-helper.h"

#define SIZE (AVX512F_LEN / 8)
#include "avx512f-mask-type.h"

static void
CALC (char *dst, char *src1, char *src2)
{
  int i;

  for (i = 0; i < SIZE; i++)
    if (i % 2)
      dst[i] = src2[SIZE / 2 + i / 2];
    else
      dst[i] = src1[SIZE / 2 + i / 2];
}

void
TEST (void)
{
  int i;
  UNION_TYPE (AVX512F_LEN, i_b) res1, res2, res3, src1, src2;
  MASK_TYPE mask = MASK_VALUE;
  char res_ref[SIZE];

  for (i = 0; i < SIZE; i++)
    {
      src1.a[i] = 10 + 3 * i;
      src2.a[i] = 20 + 5 * i;
    }

  for (i = 0; i < SIZE; i++)
    res2.a[i] = DEFAULT_VALUE;

  CALC (res_ref, src1.a, src2.a);

  res1.x = INTRINSIC (_interleavehi_epi8) (src1.x, src2.x);
  res2.x = INTRINSIC (_mask_interleavehi_epi8) (res2.x, mask,
						src1.x, src2.x);
  res3.x = INTRINSIC (_maskz_interleavehi_epi8) (mask, src1.x, src2.x);

  if (UNION_CHECK (AVX512F_LEN, i_b) (res1, res_ref))
    abort ();

  MASK_MERGE (i_b) (res_ref, mask, SIZE);
  if (UNION_CHECK (AVX512F_LEN, i_b) (res2, res_ref))
    abort ();

  MASK_ZERO (i_b) (res_ref, mask, SIZE);
  if (UNION_CHECK (AVX512F_LEN, i_b) (res3, res_ref))
    abort ();
}
