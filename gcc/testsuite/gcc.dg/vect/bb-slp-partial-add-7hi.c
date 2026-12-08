/* { dg-do compile { target { aarch64_sve || { avx512bw && avx512vl } } } } */
/* { dg-additional-options "--param=vect-bb-prefer-partial-vectors=1 -fdump-tree-slp2" } */
/* { dg-additional-options "-mavx512bw -mavx512vl -mprefer-vector-width=128" { target x86 } } */
/* { dg-additional-options "--param=aarch64-autovec-preference=sve-only -msve-vector-bits=scalable" { target aarch64_sve } } */

#include <stdint.h>

/* Test that BB SLP uses masked loads and a masked store for the
   seven-halfword integer addition without emitting .COND_ADD.  */

void
f (uint16_t *restrict x, const uint16_t *restrict y)
{
  x[0] += y[0];
  x[1] += y[1];
  x[2] += y[2];
  x[3] += y[3];
  x[4] += y[4];
  x[5] += y[5];
  x[6] += y[6];
}

/* { dg-final { scan-tree-dump-times {\n  [^\n]+ = \.MASK_LOAD \(} 2 slp2 } } */
/* { dg-final { scan-tree-dump-times {\n  \.MASK_STORE \(} 1 slp2 } } */
/* { dg-final { scan-tree-dump-not {\n  [^\n]+ = \.COND_ADD \(} slp2 } } */
/* { dg-final { scan-tree-dump-times {\n  vect_[[:alnum:]_.]+ = vect_[[:alnum:]_.]+ \+ vect_[[:alnum:]_.]+;} 1 slp2 } } */
