/* A load of the first 128 bits must clear the remaining SVE lanes even
   when the load is forwarded from a store of an existing SVE register.  */
/* { dg-do run { target aarch64_sve_hw } } */
/* { dg-options "-O2" } */

#include <arm_sve.h>

unsigned long __attribute__ ((noipa))
sum_16_bytes (unsigned char *p, svuint8_t ones)
{
  svst1_u8 (svptrue_pat_b8 (SV_VL16), p, ones);
  svuint8_t v = svld1_u8 (svptrue_pat_b8 (SV_VL16), p);
  return svaddv_u8 (svptrue_b8 (), v);
}

#define TEST(BITS, NELTS) \
  uint64_t __attribute__ ((noipa)) \
  sum_##BITS (uint##BITS##_t *p, svuint##BITS##_t x) \
  { \
    svbool_t pg = svptrue_pat_b##BITS (SV_VL##NELTS); \
    svst1_u##BITS (pg, p, x); \
    svuint##BITS##_t y = svld1_u##BITS (pg, p); \
    return svaddv_u##BITS (svptrue_b##BITS (), y); \
  }

TEST (16, 8)
TEST (32, 4)
TEST (64, 2)

int
main (void)
{
  uint8_t a[16];
  uint16_t b[8];
  uint32_t c[4];
  uint64_t d[2];

  if (sum_16_bytes (a, svdup_n_u8 (1)) != 16
      || sum_16 (b, svdup_u16 (1)) != 8
      || sum_32 (c, svdup_u32 (1)) != 4
      || sum_64 (d, svdup_u64 (1)) != 2)
    __builtin_abort ();

  return 0;
}
