/* { dg-do compile } */
/* { dg-options "-O2 -ftree-vectorize --param=aarch64-autovec-preference=sve-only -msve-vector-bits=scalable -fdump-tree-slp2" } */

#include <stdint.h>

/* Test that SVE predicate masks are not shared between SLP groups of different
   sizes that use different vector types, if the ratio between element sizes is
   not the reciprocal of the ratio between group sizes.  */

void
f (uint8_t *x, uint16_t *y)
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

  y[0] += 1;
  y[1] += 2;
  y[2] += 1;
}

/* A single mask must not be shared between x and y in GIMPLE so expect two
   masks to be set up.  */

/* { dg-final { scan-tree-dump-times {max_mask_[0-9]+ = \.WHILE_ULT \(0, 12, \{ 0, \.\.\. \}\)} 1 "slp2" } } */
/* { dg-final { scan-tree-dump-times {max_mask_[0-9]+ = \.WHILE_ULT \(0, 3, \{ 0, \.\.\. \}\)} 1 "slp2" } } */
/* { dg-final { scan-tree-dump-not {VIEW_CONVERT_EXPR} "slp2" } } */

/* { dg-final { scan-assembler-times {\tmov\tw[0-7], 12\n} 1 } } */
/* { dg-final { scan-assembler-times {\twhilelo\tp[0-7]\.b, xzr, x[0-9]+\n} 1 } } */
/* { dg-final { scan-assembler-times {\tld1b\tz[0-9]+.b, p[0-7]\/z, \[x[0-9]+[^]]*\]} 1 } } */
/* { dg-final { scan-assembler-times {\tst1b\tz[0-9]+.b, p[0-7], \[x[0-9]+[^]]*\]} 1 } } */

/* { dg-final { scan-assembler-times {\tptrue\tp[0-7]\.h, vl3\n} 1 } } */
/* { dg-final { scan-assembler-times {\tld1h\tz[0-9]+.h, p[0-7]\/z, \[x[0-9]+[^]]*\]} 1 } } */
/* { dg-final { scan-assembler-times {\tst1h\tz[0-9]+.h, p[0-7], \[x[0-9]+[^]]*\]} 1 } } */
