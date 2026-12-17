/* { dg-do run { target { ! ia32 } } } */
/* { dg-require-effective-target acev2 } */
/* { dg-options "-O2 -macev2" } */
#define DO_TEST test_acev2_op8fmxnssps
#define ACEV2
void test_acev2_op8fmxnssps ();
#include "ace-helper.h"

void calc_op8fmxnssps (__tile *dst, unsigned char *src1, unsigned char *src2, __bsr* bsr, const int imm)
{
  int i, j, k, format;
  format = (imm & 0x40) ? 1 : 0;

  for (i = 0; i < 16; i++)
    for (j = 0; j < 16; j++)
      {
	int tmp = 0;
	float scale = convert_flex_scale_to_fp32 (bsr->buf[64 + 4 * i  + (imm & 0x3)], format)
	  * convert_flex_scale_to_fp32 (bsr->buf[4 * j + ((imm & 0x18) >> 3)], format);
	for (k = 0; k < 4; k++)
	  {
	    tmp += (int) (char) ((src1[4 * i + k] & 0x8)
				  ? ((src1[4 * i + k] & 0xf) | 0xf0)
				  : (src1[4 * i + k] & 0x7))
		     * (int) (char) ((src2[4 * j + k] & 0x8)
				      ? ((src2[4 * j + k] & 0xf) | 0xf0)
				      : (src2[4 * j + k] & 0x7));
	    tmp += (int) (char) ((src1[4 * i + k] & 0x80)
				  ? (((src1[4 * i + k] & 0xf0) >> 4) | 0xf0)
				  : ((src1[4 * i + k] & 0x70) >> 4))
		     * (int) (char) ((src2[4 * j + k] & 0x80)
				  ? (((src2[4 * j + k] & 0xf0) >> 4) | 0xf0)
				  : ((src2[4 * j + k] & 0x70) >> 4));
	  }
	dst->a[16 * i + j] += (float) tmp * scale;
      }
}

void test_acev2_op8fmxnssps ()
{
  __tilecfg cfg;
  __tile dst_ref;
  __bsr bsr0;
  union512i_ub src1, src2, bsrl, bsrh;
  int m;

  for (m = 0; m < 64; m++)
    {
      src1.a[m] = 10 + 3 * m;
      src2.a[m] = 10 * m * m;
    }

  for (m = 0; m < 1024; m++)
    dst_ref.buf[m] = 0;

  init_tile_config (&cfg, &bsr0);
  fill_bsr (&bsr0, &bsrl, &bsrh);
  calc_op8fmxnssps (&dst_ref, src1.a, src2.a, &bsr0, 10);

  _tile_ace_zero (1);
  _bsr0_insertfull (bsrh.x, bsrl.x);
  _tile_op8fmxnss_ps (1, src1.x, src2.x, 10);

  CHECK_TILE_REGISTER (1, dst_ref); 

  for (m = 0; m < 1024; m++)
    dst_ref.buf[m] = 0;

  init_tile_config (&cfg, &bsr0);
  fill_bsr (&bsr0, &bsrl, &bsrh);
  calc_op8fmxnssps (&dst_ref, src1.a, src2.a, &bsr0, 88);

  _tile_ace_zero (1);
  _bsr0_insertfull (bsrh.x, bsrl.x);
  _tile_op8fmxnss_ps (1, src1.x, src2.x, 88);

  CHECK_TILE_REGISTER (1, dst_ref); 
}
