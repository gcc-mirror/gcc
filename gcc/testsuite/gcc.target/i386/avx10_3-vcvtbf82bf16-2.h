#include "avx10-helper.h"
#include "fp8-helper.h"

#define SIZE_SRC (AVX512F_LEN_HALF / 8)
#define SIZE (AVX512F_LEN / 16)
#include "avx512f-mask-type.h"

void
CALC (__bf16 *r, unsigned char *s)
{
  int i;
  for (i = 0; i < SIZE; i++)
    r[i] = convert_bf8_to_bf16 (s[i]);
}

void
TEST (void)
{
  int i,sign;
  UNION_TYPE (AVX512F_LEN, bf16_bf) res1, res2, res3;
  UNION_TYPE (AVX512F_LEN_HALF, i_b) src;
  MASK_TYPE mask = MASK_VALUE;
  __bf16 res_ref[SIZE];

  sign = 1;
  for (i = 0; i < SIZE_SRC; i++)
    {
      src.a[i] = sign * (5 * (1 << (i % 3))) + i;
      sign = -sign;
    }

  for (i = 0; i < SIZE; i++)
    res2.a[i] = DEFAULT_VALUE;

  CALC(res_ref, src.a);

  res1.x = INTRINSIC (_cvtbf8_pbh) (src.x);
  if (UNION_ROUGH_CHECK (AVX512F_LEN, bf16_bf) (res1, res_ref, 0.00000001))
    abort ();

  res2.x = INTRINSIC (_mask_cvtbf8_pbh) (res2.x, mask, src.x);
  MASK_MERGE (bf16_bf) (res_ref, mask, SIZE);
  if (UNION_ROUGH_CHECK (AVX512F_LEN, bf16_bf) (res2, res_ref, 0.00000001))
    abort ();

  res3.x = INTRINSIC (_maskz_cvtbf8_pbh) (mask, src.x);
  MASK_ZERO (bf16_bf) (res_ref, mask, SIZE);
  if (UNION_ROUGH_CHECK (AVX512F_LEN, bf16_bf) (res3, res_ref, 0.00000001))
    abort ();
}
