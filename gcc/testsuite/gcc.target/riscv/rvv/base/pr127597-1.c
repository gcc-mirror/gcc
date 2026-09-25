/* { dg-do compile } */
/* { dg-options "-O3 -march=rv64gcv -mabi=lp64d -mvector-strict-align" } */

#include <stdint.h>

#define SIV_LEN 16

void
repro_xor (unsigned char const *in, __SIZE_TYPE__ len, uint64_t d[2],
	   uint64_t out[2])
{
  uint64_t t[2];
  __builtin_memcpy (t, in + (len - SIV_LEN), SIV_LEN);
  t[0] ^= d[0];
  t[1] ^= d[1];
  out[0] = t[0];
  out[1] = t[1];
}

/* { dg-final { scan-assembler-times {vle64\.v} 1 } } */
/* { dg-final { scan-assembler-times {vle8\.v} 1 } } */
