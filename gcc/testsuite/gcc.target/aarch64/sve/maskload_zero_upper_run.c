/* PR target/128773
   A predicated load whose constant predicate enables exactly the low
   64 bits must zero the inactive lanes, even when the loaded memory was
   just written by a wider store.  The load used to be expanded into a
   V8QImode load and a paradoxical subreg, and DSE then forwarded the
   upper bytes of the store.  */
/* { dg-do run { target aarch64_sve_hw } } */
/* { dg-options "-O2" } */

#include <arm_sve.h>
#include <string.h>

extern void abort (void) __attribute__ ((noreturn));

typedef unsigned char v64qi __attribute__ ((vector_size (64)));

/* Fill a 64-byte buffer with nonzero bytes using a plain store that DSE
   can see, load it back with predicate PRED and check that every byte
   beyond the first 8 is zero.  */
#define TEST_LOAD(NAME, TYPE, PRED, LOAD) \
  void __attribute__ ((noipa)) \
  test_##NAME (void) \
  { \
    unsigned char buf[64] __attribute__ ((aligned (64))); \
    unsigned char out[256]; \
    v64qi init; \
    for (int i = 0; i < 64; ++i) \
      init[i] = i + 1; \
    memcpy (buf, &init, sizeof (init)); \
    svst1_u8 (svptrue_b8 (), out, \
      svreinterpret_u8 (LOAD (PRED, (const TYPE *) buf))); \
    for (int i = 0; i < 8; ++i) \
      if (out[i] != i + 1) \
	abort (); \
    for (int i = 8; i < (int) svcntb (); ++i) \
      if (out[i] != 0) \
	abort (); \
  }

TEST_LOAD (u64_vl1, uint64_t, svptrue_pat_b64 (SV_VL1), svld1_u64)
TEST_LOAD (f64_vl1, float64_t, svptrue_pat_b64 (SV_VL1), svld1_f64)
TEST_LOAD (u32_vl2, uint32_t, svptrue_pat_b32 (SV_VL2), svld1_u32)
TEST_LOAD (u16_vl4, uint16_t, svptrue_pat_b16 (SV_VL4), svld1_u16)
TEST_LOAD (u8_vl8, uint8_t, svptrue_pat_b8 (SV_VL8), svld1_u8)

int
main (void)
{
  test_u64_vl1 ();
  test_f64_vl1 ();
  test_u32_vl2 ();
  test_u16_vl4 ();
  test_u8_vl8 ();
  return 0;
}
