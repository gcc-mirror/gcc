/* { dg-additional-options "--param=vect-bb-prefer-partial-vectors=1" } */
/* { dg-additional-options "-mavx512bw -mavx512vl -mprefer-vector-width=256" { target { avx512bw_runtime && avx512vl_runtime } } } */
/* { dg-additional-options "-march=armv8.2-a+sve -msve-vector-bits=scalable --param=aarch64-autovec-preference=sve-only" { target aarch64_sve_hw } } */

/* Test that BB SLP updates a seventeen-byte group correctly and
   preserves the adjacent bytes.  The group is one byte larger than
   the minimum SVE vector length and fits in a partial 256-bit vector
   with the x86 options.  */
#define ELEMENT_TYPE uint8_t
#define N 17
#include "bb-slp-partial-inc-run.h"
