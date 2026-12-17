#include "avx10-helper.h"
#include "int4-fp4-helper.h"

#define SIZE (AVX512F_LEN / 16)
#define SIZE_DST (AVX512F_LEN_QUAR / 8)
#include "avx512f-mask-type.h"

void
CALC (unsigned char *r, __bf16 *s)
{
  int i;
  unsigned char low, high;

  for (i = 0; i < SIZE_DST; i++)
    {
      r[i] = 0;
      if (i < SIZE / 2)
	{
	  low = convert_bf16_to_int4 (s[i * 2], true);
	  high = convert_bf16_to_int4 (s[i * 2 + 1], true);
	  r[i] = (low & 0x0f) | ((high & 0x0f) << 4);
	}
    }
}

void
TEST (void)
{
  int i,sign;
  UNION_TYPE (AVX512F_LEN_QUAR, i_ub) res; 
  UNION_TYPE (AVX512F_LEN, bf16_bf) src;
  unsigned char res_ref[SIZE_DST];

  sign = 1;
  for (i = 0; i < SIZE; i++)
    {
      src.a[i] = (__bf16) (sign * (2.5 * (1 << (i % 3))));
      sign = -sign;
    }

  CALC(res_ref, src.a);

  res.x = INTRINSIC (_cvts_bf16_epi4) (src.x);
  if (UNION_CHECK (AVX512F_LEN_QUAR, i_ub) (res, res_ref))
    abort ();
}
