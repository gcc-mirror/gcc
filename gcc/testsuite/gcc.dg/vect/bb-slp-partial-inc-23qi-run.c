/* { dg-additional-options "--param=vect-bb-prefer-partial-vectors=1" } */
/* { dg-additional-options "-mavx512bw -mavx512vl -mprefer-vector-width=256" { target { avx512bw_runtime && avx512vl_runtime } } } */
/* { dg-additional-options "-march=armv8.2-a+sve -msve-vector-bits=scalable --param=aarch64-autovec-preference=sve-only" { target aarch64_sve_hw } } */

/* Test that BB SLP updates a twenty-three-byte group correctly and
   preserves the adjacent bytes.  The group exceeds the minimum SVE vector
   length.  At the preferred x86 width of 256 bits, the group fits in one
   vector.  */
#define ELEMENT_TYPE uint8_t
#define N 23
#include "bb-slp-partial-inc-run.h"
