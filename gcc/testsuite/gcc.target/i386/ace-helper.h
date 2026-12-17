#ifndef ACE_HELPER_H_INCLUDED
#define ACE_HELPER_H_INCLUDED
#define ACE
#define AVX512FP16
#define AVX512BF16
#include "avx512f-helper.h"
#include "fp8-helper.h"
#include "int4-fp4-helper.h"

float convert_e8m0_to_fp32 (unsigned char x)
{   
  unsigned int tmp = ((unsigned int) x) << 23;
  Floatuint32Union ux = { .u = tmp };
  if (x == 0xff)
    ux.u |= 0x1;
  return ux.f;
}

float convert_e5m3_to_fp32 (unsigned char x)
{
  unsigned int tmp, e_f, m_f;
  unsigned char e_x = (x >> 3) & 0x1f;
  unsigned char m_x = x & 0x7;
  /* NaN.  */
  if ((x & 0xff) == 0xff)
    {
      e_f = 0xff;
      m_f = 0x400000;
    }
  /* Zero.  */
  else if ((x & 0xff) == 0x00)
    return 0.0;
  /* Denormal.  */
  else if (e_x == 0)
    {
      int shift_cnt, e_adjust;
      if (m_x & 0x4)
	{
	  shift_cnt = 21;
	  e_adjust = 0;
	}
      else if (m_x & 0x2)
	{
	  shift_cnt = 22;
	  e_adjust = 1;
	}
      else
	{
	  shift_cnt = 23;
	  e_adjust = 2;
	}
      e_f = 112 - e_adjust;
      m_f = (m_x << shift_cnt) & 0x7fffff;
    }
  /* Normal.  */
  else
    {
      e_f = e_x + 112;
      m_f = m_x << 20;
    }
  tmp = (e_f << 23) | m_f;
  Floatuint32Union ux = { .u = tmp };
  return ux.f;
}

float convert_flex_scale_to_fp32 (unsigned char x, unsigned char format)
{
  switch (format)
    {
    case 1:
      return convert_e5m3_to_fp32 (x);
    case 0:
    default:
      return convert_e8m0_to_fp32 (x);
    }
}

#endif
