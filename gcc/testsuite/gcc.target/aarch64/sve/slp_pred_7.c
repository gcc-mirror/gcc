/* { dg-do compile } */
/* { dg-options "-O2 -ftree-vectorize --param=aarch64-autovec-preference=sve-only -msve-vector-bits=scalable" } */

#include <stdint.h>

/* Test that we can vectorize with SVE predication when generating vector-length
   agnostic code if the minimum possible vector length (of 16 bytes) is so much
   smaller than the number of elements to be processed that the vectorized
   statements are split between two vectors (one predicated, the other not).  */

void
f (uint8_t *x)
{
  x[0] += 1;
  x[1] += 2;
  x[2] += 1;
  x[3] += 2;
  x[4] += 1;
  x[5] += 2;
  x[6] += 1;
  x[7] += 2;
  x[8] += 1;
  x[9] += 2;
  x[10] += 1;
  x[11] += 2;
  x[12] += 1;
  x[13] += 2;
  x[14] += 1;
  x[15] += 2;
  x[16] += 1;
  x[17] += 2;
  x[18] += 1;
  x[19] += 2;
  x[20] += 1;
  x[21] += 2;
  x[22] += 1;
}

/* { dg-final { scan-assembler-times {\tptrue\tp[0-7]\.b, vl7\n} 1 } } */

/* Be specific about the addressing mode to disambiguate from a constant load.  */
/* { dg-final { scan-assembler-times {\tldr\tq[0-9]+, \[x[0-9]+\]} 1 } } */
/* { dg-final { scan-assembler-times {\tld1b\tz[0-9]+\.b, p[0-7]/z, \[x[0-9]+[^]]*\]} 1 } } */

/* { dg-final { scan-assembler-times {\tadd\tz[0-9]+\.b, z[0-9]+\.b, z[0-9]+\.b\n} 2 } } */

/* { dg-final { scan-assembler-times {\tstr\tq[0-9]+, \[x[0-9]+[^]]*\]} 1 } } */
/* { dg-final { scan-assembler-times {\tst1b\tz[0-9]+\.b, p[0-7], \[x[0-9]+[^]]*\]} 1 } } */
