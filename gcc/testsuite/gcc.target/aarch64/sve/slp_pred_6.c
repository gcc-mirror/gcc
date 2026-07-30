/* { dg-do compile } */
/* { dg-options "-O2 -ftree-vectorize --param=aarch64-autovec-preference=sve-only -msve-vector-bits=scalable" } */

#include <stdint.h>

/* Test that we do not attempt to vectorize with SVE predication when
   generating vector-length agnostic code if the minimum possible
   vector length (of 16 bytes) is smaller than the number of elements
   to be processed.  */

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
  x[16] += 1; // one more than the minimum vector length
}

/* ptrue is used as part of making an immediate constant.  */
/* { dg-final { scan-assembler-not {\twhilelo\tp[0-7]} } } */

/* Be specific about the addressing mode to disambiguate from a constant load.  */
/* { dg-final { scan-assembler-times {\tldr\tq[0-9]+, \[x[0-9]+\]} 1 } } */
/* { dg-final { scan-assembler-times {\tadd\tz[0-9]+\.b, z[0-9]+\.b, z[0-9]+\.b\n} 1 } } */
/* { dg-final { scan-assembler-times {\tstr\tq[0-9]+, \[x[0-9]+[^]]*\]} 1 } } */

/* { dg-final { scan-assembler-times {\tldrb\tw[0-9]+, \[x[0-9]+[^]]*\]} 1 } } */
/* { dg-final { scan-assembler-times {\tadd\tw[0-9]+, w[0-9]+, 1\n} 1 } } */
/* { dg-final { scan-assembler-times {\tstrb\tw[0-9]+, \[x[0-9]+[^]]*\]} 1 } } */
