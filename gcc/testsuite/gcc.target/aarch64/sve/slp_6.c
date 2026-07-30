/* { dg-do compile } */
/* { dg-options "-O2 -ftree-vectorize -msve-vector-bits=scalable -ffast-math -fno-vect-cost-model" } */

#include <stdint.h>

#define VEC_PERM(TYPE)						\
void __attribute__ ((noinline, noclone))			\
vec_slp_##TYPE (TYPE *restrict a, TYPE *restrict b, int n)	\
{								\
  TYPE x0 = b[0];						\
  TYPE x1 = b[1];						\
  TYPE x2 = b[2];						\
  for (int i = 0; i < n; ++i)					\
    {								\
      x0 += a[i * 3];						\
      x1 += a[i * 3 + 1];					\
      x2 += a[i * 3 + 2];					\
    }								\
  b[0] = x0;							\
  b[1] = x1;							\
  b[2] = x2;							\
}

#define TEST_ALL(T)				\
  T (int8_t)					\
  T (uint8_t)					\
  T (int16_t)					\
  T (uint16_t)					\
  T (int32_t)					\
  T (uint32_t)					\
  T (int64_t)					\
  T (uint64_t)					\
  T (_Float16)					\
  T (float)					\
  T (double)

TEST_ALL (VEC_PERM)

/* When this test was written, these loops couldn't use SLP.  Since changes to
   enable tail predication, SLP discovery of size 3 reduction groups instead
   succeeds, producing predicated loads such as ld1b z25.b, p7/z, [x1] for
   {b[0], b[1], b[2]}.  */

/* { dg-final { scan-assembler {\tld1b\t} } } */
/* { dg-final { scan-assembler {\tld1h\t} } } */
/* { dg-final { scan-assembler {\tld1w\t} } } */
/* { dg-final { scan-assembler-not {\tld1d\t} } } */

/* { dg-final { scan-assembler {\tst1b\t} } } */
/* { dg-final { scan-assembler {\tst1h\t} } } */
/* { dg-final { scan-assembler {\tst1w\t} } } */
/* { dg-final { scan-assembler-not {\tst1d\t} } } */

/* { dg-final { scan-assembler {\tld3b\t} } } */
/* { dg-final { scan-assembler {\tld3h\t} } } */
/* { dg-final { scan-assembler {\tld3w\t} } } */
/* { dg-final { scan-assembler {\tld3d\t} } } */

/* { dg-final { scan-assembler-not {\tuqdec} } } */
