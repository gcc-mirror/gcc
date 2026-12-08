/* { dg-do compile { target { { aarch64_sve && le } || x86 } } } */
/* { dg-additional-options "--param=vect-bb-prefer-partial-vectors=1 -fdump-tree-slp2" } */
/* { dg-additional-options "-msse2 -mprefer-vector-width=128" { target x86 } } */
/* { dg-additional-options "--param=aarch64-autovec-preference=sve-only -msve-vector-bits=128" { target aarch64_sve } } */

/* Test that BB SLP uses a full 128-bit vector for sixteen bytes
   without masking the load or store.  */
#define ELEMENT_TYPE uint8_t
#define N 16
#include "bb-slp-partial-inc.h"

/* { dg-final { scan-tree-dump {\n  [^\n]+ = MEM <vector\(16\) unsigned char} slp2 } } */
/* { dg-final { scan-tree-dump-not {\n  ([^\n]+ = \.MASK_LOAD|\.MASK_STORE) \(} slp2 } } */
