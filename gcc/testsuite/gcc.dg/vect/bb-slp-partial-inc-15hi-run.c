/* { dg-additional-options "--param=vect-bb-prefer-partial-vectors=1" } */
/* { dg-additional-options "-mavx512bw -mavx512vl -mprefer-vector-width=128" { target { avx512bw_runtime && avx512vl_runtime } } } */
/* { dg-additional-options "-march=armv8.2-a+sve -msve-vector-bits=scalable --param=aarch64-autovec-preference=sve-only" { target aarch64_sve_hw } } */

/* Test that BB SLP updates fifteen halfwords correctly and preserves the
   adjacent elements.  The group exceeds the minimum SVE vector
   length.  At the preferred x86 width of 128 bits, it would occupy
   one full vector and seven lanes of a second vector.  */
#define ELEMENT_TYPE uint16_t
#define N 15
#include "bb-slp-partial-inc-run.h"
