/* { dg-do run { target { ! ia32 } } } */
/* { dg-require-effective-target acev2 } */
/* { dg-options "-O2 -macev2" } */
#define DO_TEST test_acev2_op8fmxbf4ps
#define ACEV2
void test_acev2_op8fmxbf4ps ();
#include "ace-helper.h"

void calc_op8fmxbf4ps (__tile *dst, unsigned char *src1, unsigned char *src2, __bsr* bsr, const int imm)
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
	    tmp += shift_bf4_to_int16 (src1[4 * i + k] & 0xf)
		     * shift_bf4_to_int16 (src2[4 * j + k] & 0xf);
	    tmp += shift_bf4_to_int16 ((src1[4 * i + k] & 0xf0) >> 4)
		     * shift_bf4_to_int16 ((src2[4 * j + k] & 0xf0) >> 4);
	  }
	dst->a[16 * i + j] += shift_int32_to_fp32 (tmp, 1) * scale;
      }
}

void test_acev2_op8fmxbf4ps ()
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
  calc_op8fmxbf4ps (&dst_ref, src1.a, src2.a, &bsr0, 10);

  _tile_ace_zero (1);
  _bsr0_insertfull (bsrh.x, bsrl.x);
  _tile_op8fmxbf4_ps (1, src1.x, src2.x, 10);

  CHECK_TILE_REGISTER (1, dst_ref); 

  for (m = 0; m < 1024; m++)
    dst_ref.buf[m] = 0;

  init_tile_config (&cfg, &bsr0);
  fill_bsr (&bsr0, &bsrl, &bsrh);
  calc_op8fmxbf4ps (&dst_ref, src1.a, src2.a, &bsr0, 88);

  _tile_ace_zero (1);
  _bsr0_insertfull (bsrh.x, bsrl.x);
  _tile_op8fmxbf4_ps (1, src1.x, src2.x, 88);

  CHECK_TILE_REGISTER (1, dst_ref); 
}
