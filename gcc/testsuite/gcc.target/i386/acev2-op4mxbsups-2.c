/* { dg-do run { target { ! ia32 } } } */
/* { dg-require-effective-target acev2 } */
/* { dg-options "-O2 -macev2" } */
#define DO_TEST test_acev2_op4mxbsups
#define ACEV2
void test_acev2_op4mxbsups ();
#include "ace-helper.h"

void calc_op4mxbsups (__tile *dst, char *src1, unsigned char *src2, __bsr* bsr, const int imm)
{
  int i, j;

  for (i = 0; i < 16; i++)
    for (j = 0; j < 16; j++)
      {
	int tmp = 0;
	float scale = convert_e8m0_to_fp32 (bsr->buf[64 + 4 * i + (imm & 0x3)])
	  * convert_e8m0_to_fp32 (bsr->buf[4 * j + ((imm & 0x18) >> 3)]);
	tmp += (int) src1[4 * i] * (int) src2[4 * j];
	tmp += (int) src1[4 * i + 1] * (int) src2[4 * j + 1];
	tmp += (int) src1[4 * i + 2] * (int) src2[4 * j + 2];
	tmp += (int) src1[4 * i + 3] * (int) src2[4 * j + 3];
	dst->a[16 * i + j] += (float) tmp * scale / 4096.0;
      }
}

void test_acev2_op4mxbsups ()
{
  __tilecfg cfg;
  __tile dst_ref;
  __bsr bsr0;
  union512i_b src1;
  union512i_ub src2, bsrl, bsrh;
  int m;

  for (m = 0; m < 64; m++)
    {
      int sign = m % 2 ? 1 : -1;
      src1.a[m] = sign * (10 + 3 * m + sign);
      src2.a[m] = 10 * m * m;
    }

  for (m = 0; m < 1024; m++)
    dst_ref.buf[m] = 0;

  init_tile_config (&cfg, &bsr0);
  fill_bsr (&bsr0, &bsrl, &bsrh);
  calc_op4mxbsups (&dst_ref, src1.a, src2.a, &bsr0, 10);

  _tile_ace_zero (1);
  _bsr0_insertfull (bsrh.x, bsrl.x);
  _tile_op4mxbsu_ps (1, src1.x, src2.x, 10);

  CHECK_TILE_REGISTER (1, dst_ref); 
}
