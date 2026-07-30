/* { dg-do compile } */
/* { dg-options "-O2 -ftree-vectorize --param=aarch64-autovec-preference=prefer-sve --param=vect-bb-prefer-partial-vectors=0 -msve-vector-bits=128 -fdump-tree-slp2-details" } */

#include <stdint.h>

/* Test that an awkward-sized group of isomorphic statements is vectorized with
   SVE if the basic block vectorizer has been configured to prefer SVE over
   ASIMD and to prefer splitting groups to using partial vectors, provided that
   the vector length has been configured to provide a viable splitting point.  */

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
  x[20] += 1; // five more than the configured SVE vector length
}

/* { dg-final { scan-tree-dump-not "Re-trying analysis without preference for partial vectors" "slp2" } } */
/* { dg-final { scan-tree-dump-times "Splitting SLP group at stmt 16" 1 "slp2" } } */
/* { dg-final { scan-assembler-times {\tadd\tz[0-9]+\.b, z[0-9]+\.b, z[0-9]+\.b\n} 2 } } */
/* { dg-final { scan-assembler-not {\tadd\tv[0-9]+\.8b, v[0-9]+\.8b, v[0-9]+\.8b} } } */
