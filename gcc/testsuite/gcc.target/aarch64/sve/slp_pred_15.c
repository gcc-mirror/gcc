/* { dg-do compile } */
/* { dg-options "-O2 -ftree-vectorize --param=aarch64-autovec-preference=sve-only -msve-vector-bits=scalable -fdump-tree-slp2" } */

#include <stdint.h>

/* Test that SVE predicate masks are shared between SLP groups of the same
   size despite those groups using different vector types if those types have
   the same element size. */

void
f (uint16_t *x, _Float16 *y)
{
  x[0] += 1;
  x[1] += 2;
  x[2] += 1;
  x[3] += 2;
  x[4] += 1;
  x[5] += 2;

  y[0] += 1;
  y[1] += 2;
  y[2] += 3;
  y[3] += 4;
  y[4] += 5;
  y[5] += 6;
}

/* The six-element mask should be shared between x and y in GIMPLE.  Expect no
   conversions because they have the same truth type.  */

/* { dg-final { scan-tree-dump-times {max_mask_[0-9]+ = \.WHILE_ULT \(0, 6, \{ 0, \.\.\. \}\)} 1 "slp2" } } */
/* { dg-final { scan-tree-dump-not {VIEW_CONVERT_EXPR} "slp2" } } */

/* { dg-final { scan-assembler-times {\tptrue\tp[0-7]\.h, vl6\n} 1 } } */
/* { dg-final { scan-assembler-times {\tld1h\tz[0-9]+.h, p[0-7]\/z, \[x[0-9]+[^]]*\]} 2 } } */
/* { dg-final { scan-assembler-times {\tst1h\tz[0-9]+.h, p[0-7], \[x[0-9]+[^]]*\]} 2 } } */
