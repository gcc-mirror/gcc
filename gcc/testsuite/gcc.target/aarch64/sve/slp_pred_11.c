/* { dg-do compile } */
/* { dg-options "-O2 -ftree-vectorize --param=aarch64-autovec-preference=sve-only -msve-vector-bits=scalable -fdump-tree-slp2" } */

#include <stdint.h>

/* Test that SVE predicate masks are not shared between SLP groups of the same
   size if they use different vector types that have different element sizes.  */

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

  y[0] += 1;
  y[1] += 2;
  y[2] += 1;
  y[3] += 2;
  y[4] += 1;
  y[5] += 2;
  y[6] += 1;
}

/* A single mask must not be shared between x and y in GIMPLE so expect two
   masks to be set up.  */

/* { dg-final { scan-tree-dump-times {max_mask_[0-9]+ = \.WHILE_ULT \(0, 7, \{ 0, \.\.\. \}\)} 2 "slp2" } } */
/* { dg-final { scan-tree-dump-not {VIEW_CONVERT_EXPR} "slp2" } } */

/* { dg-final { scan-assembler-times {\tptrue\tp[0-7]\.b, vl7\n} 1 } } */
/* { dg-final { scan-assembler-times {\tptrue\tp[0-7]\.h, vl7\n} 1 } } */
