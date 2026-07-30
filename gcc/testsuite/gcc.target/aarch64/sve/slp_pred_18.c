/* { dg-do compile } */
/* { dg-options "-O2 -ftree-vectorize --param=aarch64-autovec-preference=sve-only -msve-vector-bits=scalable -fdump-tree-slp2" } */

#include <stdint.h>

/* Test that integer division is masked.  We cannot use a narrower element type
   such as int16_t with more than four lanes because integer division must be
   performed as if on the promoted type, which is 32-bit.  */

void
f (int32_t *restrict x, int32_t *restrict y)
{
  x[0] /= y[0];
  x[1] /= y[1];
  x[2] /= y[2];
}

/* { dg-final { scan-tree-dump-times {max_mask_[0-9]+ = \.WHILE_ULT \(0, 3, \{ 0, \.\.\. \}\)} 1 "slp2" } } */
/* { dg-final { scan-tree-dump {\.COND_DIV} "slp2" } } */

/* { dg-final { scan-assembler-times {\tptrue\tp[0-7]\.s, vl3\n} 1 } } */
/* { dg-final { scan-assembler-times {\tld1w\tz[0-9]+.s, p[0-7]\/z, \[x[0-9]+[^]]*\]} 2 } } */
/* { dg-final { scan-assembler-times {\tsdiv\tz[0-9]+.s, p[0-7]/m, z[0-9]+.s, z[0-9]+.s\n} 1 } } */
/* { dg-final { scan-assembler-times {\tst1w\tz[0-9]+.s, p[0-7], \[x[0-9]+[^]]*\]} 1 } } */
