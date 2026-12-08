/* { dg-additional-options "--param=vect-bb-prefer-partial-vectors=1" } */
/* { dg-additional-options "-mavx512bw -mavx512vl -mprefer-vector-width=128" { target { avx512bw_runtime && avx512vl_runtime } } } */
/* { dg-additional-options "-march=armv8.2-a+sve -msve-vector-bits=scalable --param=aarch64-autovec-preference=sve-only" { target aarch64_sve_hw } } */

/* Test that BB SLP updates a fifteen-byte group correctly and
   preserves the adjacent bytes.  The group fits in the minimum SVE
   vector length and in a 128-bit x86 vector.  */
#define ELEMENT_TYPE uint8_t
#define N 15
#include "bb-slp-partial-inc-run.h"
