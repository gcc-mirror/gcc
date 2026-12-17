/* { dg-do run } */
/* { dg-options "-O2 -march=x86-64-v3 -mavx10vpmldsabflydq" } */
/* { dg-require-effective-target avx10vpmldsabflydq } */

#define AVX10VPMLDSABFLYDQ
#define AVX10
#include <stdlib.h>

#define Q 8380417
#define QINV 58728449

static int
signextend (int a, int src, int dst)
{
  return ((a << (32 - src)) >> (32 - src)) & ((1 << dst) - 1);
}

static long long
longsignextend (long long a, int src, int dst)
{
  return ((a << (64 - src)) >> (64 - src)) & (((long long) (1) << dst) - 1);
}

static long long
longsignextendint (int a, int src, int dst)
{
  long long res = a;
  return ((res << (64 - src)) >> (64 - src)) & (((long long) (1) << dst) - 1);
}

static int
montmulq (int a, int b)
{
  long long t1, t2, t3, c;
  t1 = longsignextendint (a, 26, 51) * longsignextendint (b, 25, 51);
  t2 = (t1 & 0xffffffff) * QINV;
  t3 = (t2 & 0xffffffff) * Q;
  c = (longsignextend (t1, 51, 57) - t3) >> 32;
  return (int) (c & 0x1ffffff);
}

static void
ctbfly (int a25, int b25, int z, int* a1, int* b1)
{
  int a26 = signextend (a25, 25, 26);
  int m25 = montmulq (signextend (b25, 25, 26), z);
  int m26 = signextend (m25, 25, 26);
  *a1 = a26 + m26;
  *b1 = a26 - m26;
}

static void
gsbfly (int a25, int b25, int z, int *a1, int* b1)
{
  int a26 = signextend (a25, 25, 26);
  int b26 = signextend (b25, 25, 26);
  int m25 = montmulq (a26 - b26, z);
  *a1 = a26 + b26;
  *b1 = signextend (m25, 25, 26);
}

#include "avx10vpmldsabflydq-2.h"

#undef AVX512F_LEN
#undef AVX512F_LEN_HALF

#define AVX512VL
#define AVX512F_LEN 256
#define AVX512F_LEN_HALF 128
#include "avx10vpmldsabflydq-2.h"

#undef AVX512F_LEN
#undef AVX512F_LEN_HALF

#define AVX512F_LEN 128
#define AVX512F_LEN_HALF 128
#include "avx10vpmldsabflydq-2.h"
