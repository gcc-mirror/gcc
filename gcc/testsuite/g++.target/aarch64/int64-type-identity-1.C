// The C++ counterpart of gcc.target/aarch64/int64-type-identity-1.c.  It is
// needed separately because C++ reports a mismatch of these types as
// "invalid conversion ... [-fpermissive]" rather than as
// -Wincompatible-pointer-types, so a clean C result does not cover it.
// Pointer initialisation is the assertion: where the ACLE types and the
// DImode integer type differ, each line below is an error.

// { dg-do compile }
// { dg-options "-O2" }

#include <arm_neon.h>
#include <stdint.h>

void
check (int64x1_t s1, int64x2_t s2, uint64x1_t u1, uint64x2_t u2,
       int64_t *sp, uint64_t *up)
{
  static_assert (__is_same (__typeof__ (s1[0]), int64_t),
		 "int64x1_t element is not int64_t");
  static_assert (__is_same (__typeof__ (s2[0]), int64_t),
		 "int64x2_t element is not int64_t");
  static_assert (__is_same (__typeof__ (u1[0]), uint64_t),
		 "uint64x1_t element is not uint64_t");
  static_assert (__is_same (__typeof__ (u2[0]), uint64_t),
		 "uint64x2_t element is not uint64_t");

  int64_t *lane_s = &s1[0];
  uint64_t *lane_u = &u1[0];

  s1 = vld1_s64 (sp);
  s2 = vld1q_s64 (sp);
  u1 = vld1_u64 (up);
  u2 = vld1q_u64 (up);
  vst1_s64 (sp, s1);
  vst1q_s64 (sp, s2);
  vst1_u64 (up, u1);
  vst1q_u64 (up, u2);

  static_assert (__is_same (__typeof__ (vget_lane_s64 (s1, 0)), int64_t),
		 "vget_lane_s64");
  static_assert (__is_same (__typeof__ (vgetq_lane_u64 (u2, 0)), uint64_t),
		 "vgetq_lane_u64");

  (void) lane_s; (void) lane_u;
}
