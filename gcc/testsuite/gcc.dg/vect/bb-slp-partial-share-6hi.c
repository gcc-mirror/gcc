/* { dg-do compile { target { aarch64_sve || { avx512bw && avx512vl } } } } */
/* { dg-additional-options "--param=vect-bb-prefer-partial-vectors=1 -fdump-tree-slp2" } */
/* { dg-additional-options "-mavx512bw -mavx512vl -mprefer-vector-width=128" { target x86 } } */
/* { dg-additional-options "--param=aarch64-autovec-preference=sve-only -msve-vector-bits=scalable" { target aarch64_sve } } */

#include <stdint.h>

/* Test that predicate masks are shared between SLP groups of the same
   size that use the same vector type.  */

void
f (uint16_t *x, uint16_t *y)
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

/* Both stores must use the same mask operand.  */
/* { dg-final { scan-tree-dump-times {\n  [^\n]+ = \.MASK_LOAD \(} 2 slp2 } } */
/* { dg-final { scan-tree-dump-times {\n  \.MASK_STORE \(} 2 slp2 } } */
/* { dg-final { scan-tree-dump {\n  \.MASK_STORE \([^,\n]+, [^,\n]+, ([[:alnum:]_.]+), [^\n]+\).*\n  \.MASK_STORE \([^,\n]+, [^,\n]+, \1,} slp2 } } */
