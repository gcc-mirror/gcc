/* { dg-do run } */
/* { dg-options "-mavx10.3 -O2" } */
/* { dg-require-effective-target avx10_3 } */

#define AVX10_3
#define DO_TEST do_test
static void do_test (void);
#include "avx10-check.h"

#include "avx10_3-vpinterleave-3.c"

static void
do_test (void)
{
  char ba[N], bb[N], bd[2 * N];
  short sa[N / 2], sb[N / 2], sd[N];
  int i;

  for (i = 0; i < N; i++)
    {
      ba[i] = i * 7 + 3;
      bb[i] = -i * 9 - 5;
    }
  foo_b (bd, ba, bb);
  for (i = 0; i < 2 * N; i++)
    if (bd[i] != (i % 2 ? bb : ba)[i / 2])
      abort ();

  for (i = 0; i < N / 2; i++)
    {
      sa[i] = i * 3001 + 17;
      sb[i] = -i * 4093 - 19;
    }
  foo_w (sd, sa, sb);
  for (i = 0; i < N; i++)
    if (sd[i] != (i % 2 ? sb : sa)[i / 2])
      abort ();
}
