/* { dg-do compile } */
/* { dg-options "-O2 -ftree-vectorize --param=aarch64-autovec-preference=sve-only -msve-vector-bits=scalable -fdump-tree-slp2" } */

#include <stdint.h>

/* Test that integer addition is not masked, but loads and stores are
   still masked.  */

void
f (int16_t *restrict x, int16_t *restrict y)
{
  x[0] += y[0];
  x[1] += y[1];
  x[2] += y[2];
  x[3] += y[3];
  x[4] += y[4];
  x[5] += y[5];
  x[6] += y[6];
}

/* { dg-final { scan-tree-dump-times {max_mask_[0-9]+ = \.WHILE_ULT \(0, 7, \{ 0, \.\.\. \}\)} 1 "slp2" } } */
/* { dg-final { scan-tree-dump-not {\.COND_ADD} "slp2" } } */

/* { dg-final { scan-assembler-times {\tptrue\tp[0-7]\.h, vl7\n} 1 } } */
/* { dg-final { scan-assembler-times {\tld1h\tz[0-9]+.h, p[0-7]\/z, \[x[0-9]+[^]]*\]} 2 } } */
/* { dg-final { scan-assembler-times {\tadd\tz[0-9]+.h, z[0-9]+.h, z[0-9]+.h\n} 1 } } */
/* { dg-final { scan-assembler-times {\tst1h\tz[0-9]+.h, p[0-7], \[x[0-9]+[^]]*\]} 1 } } */
