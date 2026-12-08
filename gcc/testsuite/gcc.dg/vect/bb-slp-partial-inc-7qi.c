/* { dg-do compile { target { avx512bw && avx512vl } } } */
/* { dg-additional-options "--param=vect-bb-prefer-partial-vectors=1 -fdump-tree-slp2" } */
/* { dg-additional-options "-mavx512bw -mavx512vl -mprefer-vector-width=128" { target x86 } } */

/* Test that x86 BB SLP falls back to smaller unmasked vectors for
   seven bytes even with AVX-512BW and AVX-512VL enabled.  V8QI
   has no masked loads or stores.  */
#define ELEMENT_TYPE uint8_t
#define N 7
#include "bb-slp-partial-inc.h"

/* { dg-final { scan-tree-dump {\n  [^\n]+ = MEM <vector\([24]\) unsigned char} slp2 } } */
/* { dg-final { scan-tree-dump-not {\n  ([^\n]+ = \.MASK_LOAD|\.MASK_STORE) \(} slp2 } } */
