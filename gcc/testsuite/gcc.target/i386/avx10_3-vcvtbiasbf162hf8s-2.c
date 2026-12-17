/* { dg-do run } */
/* { dg-options "-O2 -mavx10.3" } */
/* { dg-require-effective-target avx10_3 } */

#define AVX10_3
#include "avx10_3-vcvtbiasbf162hf8s-2.h"

#undef AVX512F_LEN
#undef AVX512F_LEN_HALF

#define AVX512VL
#define AVX512F_LEN 256
#define AVX512F_LEN_HALF 128
#include "avx10_3-vcvtbiasbf162hf8s-2.h"

#undef AVX512F_LEN
#undef AVX512F_LEN_HALF

#define AVX512F_LEN 128
#define AVX512F_LEN_HALF 128
#include "avx10_3-vcvtbiasbf162hf8s-2.h"
