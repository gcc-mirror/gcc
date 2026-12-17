/* { dg-do run { target { ! ia32 } } } */
/* { dg-require-effective-target aceopfp32 } */
/* { dg-options "-O2 -maceopfp32" } */
#define DO_TEST test_aceopfp32_op1ps
#define ACEOPFP32
void test_aceopfp32_op1ps ();
#include "ace-helper.h"

void calc_op1ps (__tile *dst, float *src1, float *src2)
{
  int i, j;

  for (i = 0; i < 16; i++)
    for (j = 0; j < 16; j++)
      dst->a[i * 16 + j] += src1[i] * src2[j];
}

void test_aceopfp32_op1ps ()
{
  __tilecfg cfg;
  __tile dst_ref;
  __bsr bsr0;
  union512 src1, src2;
  int m;

  for (m = 0; m < 16; m++)
    {
      int sign;
      sign = m % 2 ? 1 : -1;
      src1.a[m] = (float) (sign * (1.5 * (1 << (m % 3))));
      sign = m % 5 ? 1 : -1;
      src2.a[m] = (float) (sign * (2.5 * (1 << (m % 3))));
    }

  for (m = 0; m < 1024; m++)
    dst_ref.buf[m] = 0;

  calc_op1ps (&dst_ref, src1.a, src2.a);

  init_tile_config (&cfg, &bsr0);
  _tile_ace_zero (1);
  _tile_op1ps (1, src1.x, src2.x);

  CHECK_TILE_REGISTER (1, dst_ref);
}
