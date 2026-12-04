/* { dg-do compile } */
/* { dg-require-effective-target aarch64_mbig_endian } */
/* Avoid a dependence on big-endian C library headers.  */
/* { dg-options "-O2 -mbig-endian -ffreestanding" } */
/* { dg-final { check-function-bodies "**" "" } } */

#include "arm_neon_test.h"

/* The lane index selects the same complex value on both endiannesses, so
   these are the instructions that the little-endian tests expect too.  */

/*
** test_vcmla_lane_f16_1:
** fcmla	v0\.4h, v1\.4h, v2\.h\[1\], #0
** ret
*/
TEST_TERNARY_N (vcmla_lane_f16, float16x4_t, float16x4_t, float16x4_t,
		float16x4_t, 1)

/*
** test_vcmla_laneq_f16_1:
** fcmla	v0\.4h, v1\.4h, v2\.h\[1\], #0
** ret
*/
TEST_TERNARY_N (vcmla_laneq_f16, float16x4_t, float16x4_t, float16x4_t,
		float16x8_t, 1)

/*
** test_vcmla_rot90_laneq_f16_3:
** dup	d2, v2\.d\[1\]
** fcmla	v0\.4h, v1\.4h, v2\.h\[1\], #90
** ret
*/
TEST_TERNARY_N (vcmla_rot90_laneq_f16, float16x4_t, float16x4_t, float16x4_t,
		float16x8_t, 3)

/*
** test_vcmlaq_lane_f16_1:
** fcmla	v0\.8h, v1\.8h, v2\.h\[1\], #0
** ret
*/
TEST_TERNARY_N (vcmlaq_lane_f16, float16x8_t, float16x8_t, float16x8_t,
		float16x4_t, 1)

/*
** test_vcmlaq_laneq_f16_3:
** fcmla	v0\.8h, v1\.8h, v2\.h\[3\], #0
** ret
*/
TEST_TERNARY_N (vcmlaq_laneq_f16, float16x8_t, float16x8_t, float16x8_t,
		float16x8_t, 3)

/*
** test_vcmla_lane_f32_0:
** fcmla	v0\.2s, v1\.2s, v2\.2s, #0
** ret
*/
TEST_TERNARY_N (vcmla_lane_f32, float32x2_t, float32x2_t, float32x2_t,
		float32x2_t, 0)

/*
** test_vcmla_laneq_f32_1:
** dup	d2, v2\.d\[1\]
** fcmla	v0\.2s, v1\.2s, v2\.2s, #0
** ret
*/
TEST_TERNARY_N (vcmla_laneq_f32, float32x2_t, float32x2_t, float32x2_t,
		float32x4_t, 1)

/*
** test_vcmlaq_lane_f32_0:
** fcmla	v0\.4s, v1\.4s, v2\.s\[0\], #0
** ret
*/
TEST_TERNARY_N (vcmlaq_lane_f32, float32x4_t, float32x4_t, float32x4_t,
		float32x2_t, 0)

/*
** test_vcmlaq_laneq_f32_1:
** fcmla	v0\.4s, v1\.4s, v2\.s\[1\], #0
** ret
*/
TEST_TERNARY_N (vcmlaq_laneq_f32, float32x4_t, float32x4_t, float32x4_t,
		float32x4_t, 1)
