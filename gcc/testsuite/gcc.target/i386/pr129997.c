/* PR target/129997 */
/* { dg-do run } */
/* { dg-options "-O2 -mavx2" } */
/* { dg-require-effective-target avx2 } */

#include "avx2-check.h"

union u
{
  float f;
  signed char s[4];
  unsigned char u[4];
};

__attribute__ ((noipa)) void
sext (long long *to, float x)
{
  union u v = { x };
  to[0] = v.s[0];
  to[1] = v.s[1];
  to[2] = v.s[2];
  to[3] = v.s[3];
}

__attribute__ ((noipa)) void
zext (long long *to, float x)
{
  union u v = { x };
  to[0] = v.u[0];
  to[1] = v.u[1];
  to[2] = v.u[2];
  to[3] = v.u[3];
}

static void
avx2_test (void)
{
  union u v = { .s = { 1, -2, 3, -4 } };
  long long s[4], u[4];

  sext (s, v.f);
  zext (u, v.f);
  for (int i = 0; i < 4; i++)
    if (s[i] != v.s[i] || u[i] != v.u[i])
      abort ();
}
