#include "avx10-helper.h"
#include <immintrin.h>

#define SIZE (AVX512F_LEN / 32)

static void
CALC (int *res, int *src1, int *src2, int *src3, int imm)
{
  int j;
  int i0, i1, i2;

  i0 = imm & 0x03;
  i1 = (imm & 0x0c) >> 2;
  i2 = (imm & 0x10) >> 4;

  for (j = 0; j < SIZE / 2; j++)
    {
      int a, b, z, a1, b1, resa_high, resb_high;
      unsigned resa_low, resb_low;

      if (i1 == 0)
	{
	  a = src1[j * 2] & 0x1ffffff;
	  b = src2[j * 2] & 0x1ffffff;
	}
      else if (i1 == 1)
	{
	  a = src1[j * 2 + 1] & 0x1ffffff;
	  b = src2[j * 2 + 1] & 0x1ffffff;
	}
      else if (i1 == 2)
	{
	  a = src2[j * 2 - j % 2] & 0x1ffffff;
	  b = src2[j * 2 - j % 2 + 2] & 0x1ffffff;
	}
      else
	{
	  a = src2[j * 2] & 0x1ffffff;
	  b = src2[j * 2 + 1] & 0x1ffffff;
	}

      if (i0 == 1)
	z = src3[j / 2 * 4 + 2] & 0x1ffffff;
      else if (i0 == 2)
	z = src3[j * 2] & 0x1ffffff;
      else
	z = src3[j / 2 * 4] & 0x1ffffff;

      if (i2 == 0)
	ctbfly (a, b, z, &a1, &b1);
      else
	gsbfly (a, b, z, &a1, &b1);

      resa_low = a1 & 0x7fffff;
      resa_high = (a1 << 6) >> 29;
      resb_low = b1 & 0x7fffff;
      resb_high = (b1 << 6) >> 29;

      res[j * 2] = resa_low + (resa_high << 13) - resa_high;
      res[j * 2 + 1] = resb_low + (resb_high << 13) - resb_high;

    }
}

static void
TEST (void)
{
  UNION_TYPE (AVX512F_LEN, i_d) src1, src2, src3, res;
  int res_ref[SIZE];
  int i, j;
  int sign = 1;

  for (i = 0; i < SIZE; i++)
    {
      src1.a[i] = i;
      src2.a[i] = sign * ((i << 3) + (i % 5));
      src3.a[i] = (i << 13) + ((i % 5) << 7) + (i % 11);
      sign = -sign;
    }

  CALC (res_ref, src1.a, src2.a, src3.a, 0);
  res.x = INTRINSIC (_mldsabflydq_epi32) (src1.x, src2.x, src3.x, 0);
  if (UNION_CHECK (AVX512F_LEN, i_d) (res, res_ref))
    abort ();

  CALC (res_ref, src1.a, src2.a, src3.a, 1);
  res.x = INTRINSIC (_mldsabflydq_epi32) (src1.x, src2.x, src3.x, 1);
  if (UNION_CHECK (AVX512F_LEN, i_d) (res, res_ref))
    abort ();

  CALC (res_ref, src1.a, src2.a, src3.a, 2);
  res.x = INTRINSIC (_mldsabflydq_epi32) (src1.x, src2.x, src3.x, 2);
  if (UNION_CHECK (AVX512F_LEN, i_d) (res, res_ref))
    abort ();

  CALC (res_ref, src1.a, src2.a, src3.a, 4);
  res.x = INTRINSIC (_mldsabflydq_epi32) (src1.x, src2.x, src3.x, 4);
  if (UNION_CHECK (AVX512F_LEN, i_d) (res, res_ref))
    abort ();

  CALC (res_ref, src1.a, src2.a, src3.a, 5);
  res.x = INTRINSIC (_mldsabflydq_epi32) (src1.x, src2.x, src3.x, 5);
  if (UNION_CHECK (AVX512F_LEN, i_d) (res, res_ref))
    abort ();

  CALC (res_ref, src1.a, src2.a, src3.a, 6);
  res.x = INTRINSIC (_mldsabflydq_epi32) (src1.x, src2.x, src3.x, 6);
  if (UNION_CHECK (AVX512F_LEN, i_d) (res, res_ref))
    abort ();

  CALC (res_ref, src1.a, src2.a, src3.a, 8);
  res.x = INTRINSIC (_mldsabflydq_epi32) (src1.x, src2.x, src3.x, 8);
  if (UNION_CHECK (AVX512F_LEN, i_d) (res, res_ref))
    abort ();

  CALC (res_ref, src1.a, src2.a, src3.a, 9);
  res.x = INTRINSIC (_mldsabflydq_epi32) (src1.x, src2.x, src3.x, 9);
  if (UNION_CHECK (AVX512F_LEN, i_d) (res, res_ref))
    abort ();

  CALC (res_ref, src1.a, src2.a, src3.a, 10);
  res.x = INTRINSIC (_mldsabflydq_epi32) (src1.x, src2.x, src3.x, 10);
  if (UNION_CHECK (AVX512F_LEN, i_d) (res, res_ref))
    abort ();

  CALC (res_ref, src1.a, src2.a, src3.a, 12);
  res.x = INTRINSIC (_mldsabflydq_epi32) (src1.x, src2.x, src3.x, 12);
  if (UNION_CHECK (AVX512F_LEN, i_d) (res, res_ref))
    abort ();

  CALC (res_ref, src1.a, src2.a, src3.a, 13);
  res.x = INTRINSIC (_mldsabflydq_epi32) (src1.x, src2.x, src3.x, 13);
  if (UNION_CHECK (AVX512F_LEN, i_d) (res, res_ref))
    abort ();

  CALC (res_ref, src1.a, src2.a, src3.a, 14);
  res.x = INTRINSIC (_mldsabflydq_epi32) (src1.x, src2.x, src3.x, 14);
  if (UNION_CHECK (AVX512F_LEN, i_d) (res, res_ref))
    abort ();

  CALC (res_ref, src1.a, src2.a, src3.a, 16);
  res.x = INTRINSIC (_mldsabflydq_epi32) (src1.x, src2.x, src3.x, 16);
  if (UNION_CHECK (AVX512F_LEN, i_d) (res, res_ref))
    abort ();

  CALC (res_ref, src1.a, src2.a, src3.a, 17);
  res.x = INTRINSIC (_mldsabflydq_epi32) (src1.x, src2.x, src3.x, 17);
  if (UNION_CHECK (AVX512F_LEN, i_d) (res, res_ref))
    abort ();

  CALC (res_ref, src1.a, src2.a, src3.a, 18);
  res.x = INTRINSIC (_mldsabflydq_epi32) (src1.x, src2.x, src3.x, 18);
  if (UNION_CHECK (AVX512F_LEN, i_d) (res, res_ref))
    abort ();

  CALC (res_ref, src1.a, src2.a, src3.a, 20);
  res.x = INTRINSIC (_mldsabflydq_epi32) (src1.x, src2.x, src3.x, 20);
  if (UNION_CHECK (AVX512F_LEN, i_d) (res, res_ref))
    abort ();

  CALC (res_ref, src1.a, src2.a, src3.a, 21);
  res.x = INTRINSIC (_mldsabflydq_epi32) (src1.x, src2.x, src3.x, 21);
  if (UNION_CHECK (AVX512F_LEN, i_d) (res, res_ref))
    abort ();

  CALC (res_ref, src1.a, src2.a, src3.a, 22);
  res.x = INTRINSIC (_mldsabflydq_epi32) (src1.x, src2.x, src3.x, 22);
  if (UNION_CHECK (AVX512F_LEN, i_d) (res, res_ref))
    abort ();

  CALC (res_ref, src1.a, src2.a, src3.a, 24);
  res.x = INTRINSIC (_mldsabflydq_epi32) (src1.x, src2.x, src3.x, 24);
  if (UNION_CHECK (AVX512F_LEN, i_d) (res, res_ref))
    abort ();

  CALC (res_ref, src1.a, src2.a, src3.a, 25);
  res.x = INTRINSIC (_mldsabflydq_epi32) (src1.x, src2.x, src3.x, 25);
  if (UNION_CHECK (AVX512F_LEN, i_d) (res, res_ref))
    abort ();

  CALC (res_ref, src1.a, src2.a, src3.a, 26);
  res.x = INTRINSIC (_mldsabflydq_epi32) (src1.x, src2.x, src3.x, 26);
  if (UNION_CHECK (AVX512F_LEN, i_d) (res, res_ref))
    abort ();

  CALC (res_ref, src1.a, src2.a, src3.a, 28);
  res.x = INTRINSIC (_mldsabflydq_epi32) (src1.x, src2.x, src3.x, 28);
  if (UNION_CHECK (AVX512F_LEN, i_d) (res, res_ref))
    abort ();

  CALC (res_ref, src1.a, src2.a, src3.a, 29);
  res.x = INTRINSIC (_mldsabflydq_epi32) (src1.x, src2.x, src3.x, 29);
  if (UNION_CHECK (AVX512F_LEN, i_d) (res, res_ref))
    abort ();

  CALC (res_ref, src1.a, src2.a, src3.a, 30);
  res.x = INTRINSIC (_mldsabflydq_epi32) (src1.x, src2.x, src3.x, 30);
  if (UNION_CHECK (AVX512F_LEN, i_d) (res, res_ref))
    abort ();
}
