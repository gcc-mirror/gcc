#ifndef INT4_FP4_HELPER_UNCLUDED
#define INT4_FP4_HELPER_UNCLUDED

#include <stdint.h>
#include <inttypes.h>
#include "fp8-helper.h"

static unsigned char
convert_bf16_to_bf4 (__bf16 x)
{
  BFloat16Union ux = { .bf16 = x };
  const unsigned short bf16_bias = 127, bf4_bias = 1;
  unsigned short sign = (ux.u16 & 0x8000) >> 12;
  unsigned short e_bf16 = (ux.u16 & 0x7f80) >> 7;
  unsigned short m_bf16 = ux.u16 & 0x007f;

  /* NaN or Infinity. */
  if (e_bf16 == 0xff)
    return m_bf16 ? 0x8 : ((0x3 << 1) | 0x1 | sign);
  /* Zero */
  if (x == 0)
    return sign;
  /* Overflow */
  else if ((e_bf16 > bf16_bias - bf4_bias + 3)
          || ((e_bf16 == bf16_bias - bf4_bias + 3)
	      && ((m_bf16 >= 0x60)
		  || ((0x3f >= m_bf16) && (m_bf16 > 0x20)))))
    return (0x3 << 1) | 0x1 | sign;
  /* Underflow */
  else if ((e_bf16 < bf16_bias - bf4_bias - 1)
	   || ((e_bf16 == bf16_bias - bf4_bias - 1) && (m_bf16 == 0x00)))
    return sign;
  /* Underflow */
  else if (((e_bf16 == bf16_bias - bf4_bias - 1) && (m_bf16 != 0x00))
	   || ((e_bf16 == bf16_bias - bf4_bias) && (m_bf16 < 0x40)))
    return 0x1 | sign;
  /* Underflow */
  else if ((e_bf16 == bf16_bias - bf4_bias) && (m_bf16 >= 0x40))
    return (0x1 << 1) | sign;
  /* Normal value */
  else
    {
      unsigned short rnex = ux.u16 + 0x1f + (m_bf16 >> 6);
      unsigned char e = ((rnex & 0x7f80) >> 7) - (bf16_bias - bf4_bias);
      unsigned char m = (rnex >> 6) & 0x1;
      return (e << 1) | m | sign;
    }
}

static unsigned char
convert_bf16_to_bf4_bias (__bf16 x, unsigned char b)
{
  BFloat16Union ux = { .bf16 = x };
  const unsigned short bf16_bias = 127, bf4_bias = 1;
  unsigned short sign = (ux.u16 & 0x8000) >> 12;
  unsigned short e_bf16 = (ux.u16 & 0x7f80) >> 7;
  unsigned short m_bf16 = ux.u16 & 0x007f;

  unsigned short x_bias = ux.u16 + (b >> 2);
  unsigned short e_bf16_bias = (x_bias & 0x7f80) >> 7;
  unsigned short m_bf16_bias = x_bias & 0x007f;

  /* NaN or Infinity. */
  if (e_bf16 == 0xff)
    return m_bf16 ? 0x8 : ((0x3 << 1) | 0x1 | sign);
  /* Overflow */
  else if (e_bf16_bias > bf16_bias - bf4_bias + 3)
    return (0x3 << 1) | 0x1 | sign;
  /* Input too small or zero */
  else if (e_bf16 <= bf16_bias - bf4_bias - 9)
    return sign;
  /* Underflow */
  else if (e_bf16_bias <= bf16_bias - bf4_bias)
    {
      unsigned int m = m_bf16 | 0x0080;
      unsigned int sc = bf16_bias - bf4_bias - e_bf16;
      unsigned int e;
      m = m + ((b << sc) >> 1);
      e = (m >> (sc + 8)) & 0x1;
      m = (m >> (sc + 7)) & 0x1;
      return (e << 1) | m | sign;
    }
  /* Normal value */
  else
    {
      unsigned char e = ((x_bias & 0x7f80) >> 7) - (bf16_bias - bf4_bias);
      unsigned char m = (m_bf16_bias >> 6) & 0x1;
      return (e << 1) | m | sign;
    }
}

static unsigned char
convert_bf16_to_int4 (__bf16 x, bool sign)
{
  BFloat16Union ux = { .bf16 = x };
  unsigned short e_bf16 = (ux.u16 & 0x7f80) >> 7;

  if (e_bf16 == 0xff)
    {
      unsigned short m_bf16 = ux.u16 & 0x007f;
      unsigned short s_bf16 = (ux.u16 & 0x8000) >> 15;
      return sign ? (m_bf16 ? 0 : s_bf16 ? 0x8 : 0x7)
		  : (m_bf16 ? 0 : s_bf16 ? 0x0 : 0xf);
    }

  if ((float) x >= (sign ? 7.0f : 15.0f))
    return sign ? 0x7 : 0xf;

  int tmp = _mm_cvt_ss2si (_mm_set_ss ((float) x));

  return sign ? (tmp <= -8 ? 0x8 : tmp & 0xf)
	      : (tmp <= 0 ? 0x0 : tmp & 0xf);
}

static unsigned char
convert_fp16_to_bf4 (_Float16 x)
{
  HFloat16Union ux = { .f16 = x };
  const unsigned short fp16_bias = 15, bf4_bias = 1;
  unsigned short sign = (ux.u16 & 0x8000) >> 12;
  unsigned short e_fp16 = (ux.u16 & 0x7c00) >> 10;
  unsigned short m_fp16 = ux.u16 & 0x03ff;

  /* NaN or Infinity. */
  if (e_fp16 == 0x1f)
    return m_fp16 ? 0x8 : ((0x3 << 1) | 0x1 | sign);
  /* Zero */
  if (x == 0)
    return sign;
  /* Overflow */
  else if ((e_fp16 > fp16_bias - bf4_bias + 3)
          || ((e_fp16 == fp16_bias - bf4_bias + 3)
	      && ((m_fp16 >= 0x300)
		  || ((0x1ff >= m_fp16) && (m_fp16 > 0x100)))))
    return (0x3 << 1) | 0x1 | sign;
  /* Underflow */
  else if ((e_fp16 < fp16_bias - bf4_bias - 1)
	   || ((e_fp16 == fp16_bias - bf4_bias - 1) && (m_fp16 == 0x000)))
    return sign;
  /* Underflow */
  else if (((e_fp16 == fp16_bias - bf4_bias - 1) && (m_fp16 != 0x000))
	   || ((e_fp16 == fp16_bias - bf4_bias) && (m_fp16 < 0x200)))
    return 0x1 | sign;
  /* Underflow */
  else if ((e_fp16 == fp16_bias - bf4_bias) && (m_fp16 >= 0x200))
    return (0x1 << 1) | sign;
  /* Normal value */
  else
    {
      unsigned short rnex = ux.u16 + 0xff + (m_fp16 >> 9);
      unsigned char e = ((rnex & 0x7c00) >> 10) - (fp16_bias - bf4_bias);
      unsigned char m = (rnex >> 9) & 0x1;
      return (e << 1) | m | sign;
    }
}

static unsigned char
convert_fp16_to_bf4_bias (_Float16 x, unsigned char b)
{
  HFloat16Union ux = { .f16 = x };
  const unsigned short fp16_bias = 15, bf4_bias = 1;
  unsigned short sign = (ux.u16 & 0x8000) >> 12;
  unsigned short e_fp16 = (ux.u16 & 0x7c00) >> 10;
  unsigned short m_fp16 = ux.u16 & 0x03ff;

  unsigned short x_bias = ux.u16 + (b << 1);
  unsigned short e_fp16_bias = (x_bias & 0x7c00) >> 10;
  unsigned short m_fp16_bias = x_bias & 0x03ff;

  /* NaN or Infinity. */
  if (e_fp16 == 0x1f)
    return m_fp16 ? 0x8 : ((0x3 << 1) | 0x1 | sign);
  /* Overflow */
  else if (e_fp16_bias > fp16_bias - bf4_bias + 3)
    return (0x3 << 1) | 0x1 | sign;
  /* Input too small or zero */
  else if (e_fp16 <= fp16_bias - bf4_bias - 9)
    return sign;
  /* Underflow */
  else if (e_fp16_bias <= fp16_bias - bf4_bias)
    {
      unsigned int m = m_fp16 | 0x0400;
      unsigned int sc = fp16_bias - bf4_bias - e_fp16 + 2;
      unsigned int e;
      m = m + (b << sc);
      e = (m >> (sc + 9)) & 0x1;
      m = (m >> (sc + 8)) & 0x1;
      return (e << 1) | m | sign;
    }
  /* Normal value */
  else
    {
      unsigned char e = ((x_bias & 0x7c00) >> 10) - (fp16_bias - bf4_bias);
      unsigned char m = (m_fp16_bias >> 9) & 0x1;
      return (e << 1) | m | sign;
    }
}

static unsigned char
convert_fp16_to_int4 (_Float16 x, bool sign)
{
  HFloat16Union ux = { .f16 = x };
  unsigned short e_fp16 = (ux.u16 & 0x7c00) >> 10;

  if (e_fp16 == 0x1f)
    {
      unsigned short m_fp16 = ux.u16 & 0x03ff;
      unsigned short s_fp16 = (ux.u16 & 0x8000) >> 15;
      return sign ? (m_fp16 ? 0 : s_fp16 ? 0x8 : 0x7)
		  : (m_fp16 ? 0 : s_fp16 ? 0x0 : 0xf);
    }

  int tmp = _mm_cvt_ss2si (_mm_set_ss ((float) x));

  return sign ? (tmp >= 7 ? 0x7 : tmp <= -8 ? 0x8 : tmp & 0xf)
	      : (tmp >= 15 ? 0xf : tmp <= 0 ? 0x0 : tmp & 0xf);
}

static short
shift_bf4_to_int16 (unsigned char x)
{
  short res = 0;
  unsigned char exp = (x & 0x6) >> 1;
  res = exp ? ((x & 0x1) | 0x2) : (x & 0x1);
  exp = exp ? (exp - 1) : 0;
  res = res << exp;
  return (x & 0x8) ? -res : res;
}

static float
shift_int32_to_fp32 (int x, int type)
{
  if (x == 0)
    return 0.0;
  unsigned int sign = x < 0 ? 1 : 0;
  unsigned int magnitude = sign ? -x : x;
  unsigned int mantissa, exp, res, frac;
  int jbit = 31;
  while ((magnitude & 0x80000000) == 0)
    {
      jbit--;
      magnitude <<= 1;
    }
  mantissa = magnitude >> 8;
  exp = type ? 127 + jbit - 2 : 127 + jbit;
  frac = mantissa & 0x7fffff;

  res = (sign << 31) | (exp << 23) | frac;
  Floatuint32Union ux = { .u = res };

  return ux.f;
}
#endif
