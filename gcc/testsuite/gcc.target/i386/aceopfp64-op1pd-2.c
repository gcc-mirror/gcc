/* { dg-do run { target { ! ia32 } } } */
/* { dg-require-effective-target aceopfp64 } */
/* { dg-options "-O2 -maceopfp64" } */
#define DO_TEST test_aceopfp64_op1pd
#define ACEOPFP64
void test_aceopfp64_op1pd ();
#include "ace-helper.h"

void calc_op1pd (__tile *dst, double *src1_lo, double *src1_hi, double *src2)
{
  int i, j;

  for (i = 0; i < 16; i++)
    for (j = 0; j < 8; j++)
      if (i < 8)
	dst->c[i * 8 + j] += src1_lo[i] * src2[j];
      else
	dst->c[i * 8 + j] += src1_hi[i - 8] * src2[j];
}

void test_aceopfp64_op1pd ()
{
  __tilecfg cfg;
  __tile dst_ref;
  __bsr bsr0;
  union512d src1_lo, src1_hi, src2;
  int m;

  for (m = 0; m < 8; m++)
    {
      int sign;
      sign = m % 2 ? 1 : -1;
      src1_lo.a[m] = (double) (sign * (1.5 * (1 << (m % 3))));
      sign = m % 5 ? 1 : -1;
      src1_hi.a[m] = (double) (sign * (2.5 * (1 << (m % 3))));
      sign = m % 7 ? 1 : -1;
      src2.a[m] = (double) (sign * (3.5 * (1 << (m % 3))));
    }

  for (m = 0; m < 1024; m++)
    dst_ref.buf[m] = 0;

  calc_op1pd (&dst_ref, src1_lo.a, src1_hi.a, src2.a);

  init_tile_config (&cfg, &bsr0);
  _tile_ace_zero (1);
  _tile_op1pd (1, src1_lo.x, src1_hi.x, src2.x);

  CHECK_TILE_REGISTER (1, dst_ref);
}
