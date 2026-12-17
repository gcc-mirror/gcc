#include "avx10-helper.h"
#include "int4-fp4-helper.h"

#define SIZE (AVX512F_LEN / 16)
#define SIZE_DST (AVX512F_LEN_QUAR / 8)
#include "avx512f-mask-type.h"

void
CALC (unsigned char *r, unsigned char *s1, __bf16 *s2)
{
  int i;
  unsigned char low, high;

  for (i = 0; i < SIZE_DST; i++)
    {
      r[i] = 0;
      if (i < SIZE / 2)
	{
	  low = convert_bf16_to_bf4_bias (s2[i * 2], s1[i * 4]);
	  high = convert_bf16_to_bf4_bias (s2[i * 2 + 1], s1[i * 4 + 2]);
	  r[i] = (low & 0x0f) | ((high & 0x0f) << 4);
	}
    }
}

void
TEST (void)
{
  int i,sign;
  UNION_TYPE (AVX512F_LEN_QUAR, i_ub) res; 
  UNION_TYPE (AVX512F_LEN, i_ub) src1;
  UNION_TYPE (AVX512F_LEN, bf16_bf) src2;
  unsigned char res_ref[SIZE_DST];

  sign = 1;
  for (i = 0; i < SIZE; i++)
    {
      src1.a[i * 2] = (i % 7) + (1 << (i / 5));
      src1.a[i * 2 + 1] = (i % 5) + (1 << (i / 7));
      src2.a[i] = (__bf16) (sign * (2.5 * (1 << (i % 3))));
      sign = -sign;
    }

  CALC(res_ref, src1.a, src2.a);

  res.x = INTRINSIC (_cvts_biasbf16_bf4) (src1.x, src2.x);
  if (UNION_CHECK (AVX512F_LEN_QUAR, i_ub) (res, res_ref))
    abort ();
}
