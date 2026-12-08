/* { dg-do compile { target { aarch64_sve || { avx512bw && avx512vl } } } } */
/* { dg-additional-options "--param=vect-bb-prefer-partial-vectors=1 -fdump-tree-slp2" } */
/* { dg-additional-options "-mavx512bw -mavx512vl -mprefer-vector-width=256" { target x86 } } */
/* { dg-additional-options "--param=aarch64-autovec-preference=sve-only -msve-vector-bits=256" { target aarch64_sve } } */

/* Test that BB SLP uses a masked load and store for twenty-three bytes
   when the configured vector width is 256 bits.  */
#define ELEMENT_TYPE uint8_t
#define N 23
#include "bb-slp-partial-inc.h"

/* { dg-final { scan-tree-dump-times {\n  [^\n]+ = \.MASK_LOAD \(} 1 slp2 } } */
/* { dg-final { scan-tree-dump-times {\n  \.MASK_STORE \(} 1 slp2 } } */
