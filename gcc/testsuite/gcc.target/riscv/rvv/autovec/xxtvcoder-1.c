/* { dg-do compile } */
/* { dg-additional-options "-march=rv32gcv_xxtvcoder -mabi=ilp32d -fno-vect-cost-model" { target { rv32 } } } */
/* { dg-additional-options "-march=rv64gcv_xxtvcoder -mabi=lp64d -fno-vect-cost-model" { target { rv64 } } } */

#include <stdint-gcc.h>

/* Keep these inputs independent of Zvabd's supported element widths.  */
#define ABD(TYPE, EXT) \
  __attribute__((noipa)) void \
  abd_##TYPE (TYPE *__restrict dst, const TYPE *__restrict a, \
	      const TYPE *__restrict b, int n) \
  { \
    int i; \
    for (i = 0; i < n; ++i) \
      { \
	EXT d = (EXT) a[i] - (EXT) b[i]; \
	dst[i] = d < 0 ? -d : d; \
      } \
  }

#define WABD(TYPE, WIDE) \
  __attribute__((noipa)) void \
  wabd_##TYPE (WIDE *__restrict dst, const TYPE *__restrict a, \
	       const TYPE *__restrict b, int n) \
  { \
    int i; \
    for (i = 0; i < n; ++i) \
      { \
	int64_t d = (int64_t) a[i] - (int64_t) b[i]; \
	dst[i] += d < 0 ? -d : d; \
      } \
  }

ABD (int8_t, int64_t)
ABD (uint8_t, int64_t)
ABD (int16_t, int64_t)
ABD (uint16_t, int64_t)
ABD (int32_t, int64_t)
ABD (uint32_t, int64_t)
ABD (int64_t, int64_t)

/* This full-range unsigned form currently uses an ordinary RVV comparison
   and subtracts, one masked: the vectorizer does not recognize it as an
   absolute-difference operation.  SEW64 unsigned instruction selection is
   covered by the intrinsic tests.  */
__attribute__((noipa)) void
abd_uint64_t (uint64_t *__restrict dst, const uint64_t *__restrict a,
	      const uint64_t *__restrict b, int n)
{
  int i;
  for (i = 0; i < n; ++i)
    dst[i] = a[i] > b[i] ? a[i] - b[i] : b[i] - a[i];
}

WABD (int8_t, uint16_t)
WABD (uint8_t, uint16_t)
WABD (int16_t, uint32_t)
WABD (uint16_t, uint32_t)
WABD (int32_t, uint64_t)
WABD (uint32_t, uint64_t)

/* { dg-final { scan-assembler-times {\txt\.vabd\.vv} 4 } } */
/* { dg-final { scan-assembler-times {\txt\.vabdu\.vv} 3 } } */
/* { dg-final { scan-assembler-times {\txt\.vwaba\.vv} 3 } } */
/* { dg-final { scan-assembler-times {\txt\.vwabau\.vv} 3 } } */
