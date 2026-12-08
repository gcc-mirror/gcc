/* { dg-do compile { target { { aarch64_sve && le } || { avx512bw && avx512vl } } } } */
/* { dg-additional-options "--param=vect-bb-prefer-partial-vectors=1 -fdump-tree-slp2" } */
/* { dg-additional-options "-mavx512bw -mavx512vl -mprefer-vector-width=128" { target x86 } } */
/* { dg-additional-options "--param=aarch64-autovec-preference=sve-only -msve-vector-bits=128" { target aarch64_sve } } */

/* Test that BB SLP uses an unmasked vector of eight halfwords
   followed by a masked load and store for the seven-halfword tail.  */
#define ELEMENT_TYPE uint16_t
#define N 15
#include "bb-slp-partial-inc.h"

/* { dg-final { scan-tree-dump-times {\n  [^\n]+ = \.MASK_LOAD \(} 1 slp2 } } */
/* { dg-final { scan-tree-dump-times {\n  \.MASK_STORE \(} 1 slp2 } } */
/* { dg-final { scan-tree-dump-times {\n  [^\n]+ = MEM <vector\(8\) short unsigned int>} 1 slp2 } } */
/* { dg-final { scan-tree-dump-times {\n  MEM <vector\(8\) short unsigned int>[^\n]* =} 1 slp2 } } */
