/* { dg-do compile } */
/* { dg-options "-O2 -ftree-vectorize --param=aarch64-autovec-preference=prefer-asimd --param=vect-bb-prefer-partial-vectors=1 -fdump-tree-slp2-details" } */

#include <stdint.h>

/* Test that an awkward-sized group of isomorphic statements is vectorized with
   ASIMD if the basic block vectorizer has been configured to prefer ASIMD over
   SVE, even if it has also been configured to prefer using partial vectors to
   splitting groups.  (The preference to use partial vectors can delay but not
   prevent vectorization using ASIMD because the group can still be split as
   a fallback.)  */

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
  x[14] += 1; // one less than the ASIMD vector length
}

/* { dg-final { scan-tree-dump-times "Re-trying analysis without preference for partial vectors" 1 "slp2" } } */
/* { dg-final { scan-assembler-not {\tadd\tz[0-9]+\.b, z[0-9]+\.b, z[0-9]+\.b\n} } } */
/* { dg-final { scan-assembler-times {\tadd\tv[0-9]+\.8b, v[0-9]+\.8b, v[0-9]+\.8b} 1 } } */
