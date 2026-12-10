/* { dg-do compile } */
/* { dg-options "-O3 -march=armv8-a -fno-vect-cost-model -fno-unroll-loops --param=aarch64-autovec-mode=V2SI" } */

#pragma GCC target "+nosve"

#include <stdint.h>

#define N 1024

uint16_t ua[N], ub[N];
int16_t sa[N], sb[N];

unsigned int
usad16 (void)
{
  unsigned int sum = 0;
  for (int i = 0; i < N; ++i)
    sum += __builtin_abs ((int) ua[i] - (int) ub[i]);
  return sum;
}

unsigned int
ssad16 (void)
{
  unsigned int sum = 0;
  for (int i = 0; i < N; ++i)
    {
      int d = (int) sa[i] - (int) sb[i];
      sum += __builtin_abs (d);
    }
  return sum;
}

/* Force V4HI inputs and V2SI accumulators, the 64-bit D-register form.  */
/* { dg-final { scan-assembler {\tuabd\tv[0-9]+\.4h, v[0-9]+\.4h, v[0-9]+\.4h} } } */
/* { dg-final { scan-assembler {\tsabd\tv[0-9]+\.4h, v[0-9]+\.4h, v[0-9]+\.4h} } } */
/* { dg-final { scan-assembler-times {\tuadalp\tv[0-9]+\.2s, v[0-9]+\.4h} 2 } } */
