/* The ACLE spells the 64-bit Advanced SIMD element and memory types int64_t
   and uint64_t.  Those are target-SPELLED types: a target with a 64-bit long
   may still define int64_t as 'long long int', in which case the ACLE types
   are distinct from the DImode integer type that make_or_reuse_type returns.
   Check that the intrinsics use the spelling and not the mode, which is a
   no-op where the two coincide and catches a regression where they do not.  */

/* { dg-do compile } */
/* { dg-options "-O2" } */

#include <arm_neon.h>
#include <stdint.h>

void
check (int64x1_t s1, int64x2_t s2, uint64x1_t u1, uint64x2_t u2,
       int64_t *sp, uint64_t *up)
{
  /* The vector element type.  */
  _Static_assert (__builtin_types_compatible_p (__typeof__ (s1[0]), int64_t),
		  "int64x1_t element is not int64_t");
  _Static_assert (__builtin_types_compatible_p (__typeof__ (s2[0]), int64_t),
		  "int64x2_t element is not int64_t");
  _Static_assert (__builtin_types_compatible_p (__typeof__ (u1[0]), uint64_t),
		  "uint64x1_t element is not uint64_t");
  _Static_assert (__builtin_types_compatible_p (__typeof__ (u2[0]), uint64_t),
		  "uint64x2_t element is not uint64_t");

  /* A pointer to a lane must be the pointer type the ACLE documents.  */
  int64_t *lane_s = &s1[0];
  uint64_t *lane_u = &u1[0];

  /* The memory operands of the loads and stores.  */
  s1 = vld1_s64 (sp);
  s2 = vld1q_s64 (sp);
  u1 = vld1_u64 (up);
  u2 = vld1q_u64 (up);
  vst1_s64 (sp, s1);
  vst1q_s64 (sp, s2);
  vst1_u64 (up, u1);
  vst1q_u64 (up, u2);

  /* The lane accessors.  */
  _Static_assert (__builtin_types_compatible_p (__typeof__ (vget_lane_s64 (s1, 0)),
						int64_t), "vget_lane_s64");
  _Static_assert (__builtin_types_compatible_p (__typeof__ (vgetq_lane_u64 (u2, 0)),
						uint64_t), "vgetq_lane_u64");

  (void) lane_s; (void) lane_u;
}
