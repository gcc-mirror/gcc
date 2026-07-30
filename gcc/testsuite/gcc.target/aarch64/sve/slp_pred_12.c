/* { dg-do compile } */
/* { dg-options "-O2 -ftree-vectorize --param=aarch64-autovec-preference=sve-only -msve-vector-bits=scalable -fdump-tree-slp2" } */

#include <stdint.h>

/* Test that SVE predicate masks are shared between SLP groups despite those
   groups having different sizes and using vector types that have different
   element sizes, if the ratio between element sizes is the reciprocal of the
   ratio between group sizes.  */

void
f (uint8_t *x, uint32_t *y)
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

/* A twelve-element mask should be shared between x and y in GIMPLE, although y
   has only three active elements.  Expect two conversions: one for the load
   operation and one for the store operation.
 */

/* { dg-final { scan-tree-dump-times {max_mask_[0-9]+ = \.WHILE_ULT \(0, 12, \{ 0, \.\.\. \}\)} 1 "slp2" } } */
/* { dg-final { scan-tree-dump-times {VIEW_CONVERT_EXPR<vector\(\[4,4\]\) <signed-boolean:4>>\(slp_mask_[0-9]+\)} 2 "slp2" } } */

/* Although the mask is shared in GIMPLE, the 'fre' (redundancy elimination)
   pass converts it to separate constants.  It does so even if both masks
   require a mov and whilelo (which is not the case here).  */

/* { dg-final { scan-assembler-times {\tmov\tw[0-7], 12\n} 1 } } */
/* { dg-final { scan-assembler-times {\twhilelo\tp[0-7]\.b, xzr, x[0-9]+\n} 1 } } */
/* { dg-final { scan-assembler-times {\tld1b\tz[0-9]+.b, p[0-7]\/z, \[x[0-9]+[^]]*\]} 1 } } */
/* { dg-final { scan-assembler-times {\tst1b\tz[0-9]+.b, p[0-7], \[x[0-9]+[^]]*\]} 1 } } */

/* { dg-final { scan-assembler-times {\tptrue\tp[0-7]\.s, vl3\n} 1 } } */
/* { dg-final { scan-assembler-times {\tld1w\tz[0-9]+.s, p[0-7]\/z, \[x[0-9]+[^]]*\]} 1 } } */
/* { dg-final { scan-assembler-times {\tst1w\tz[0-9]+.s, p[0-7], \[x[0-9]+[^]]*\]} 1 } } */
