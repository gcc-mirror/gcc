/* { dg-do compile } */
/* { dg-final { check-function-bodies "**" "" } } */

#include "arm_neon_test.h"

/*
** test_vcmla_f16:
** fcmla	v0\.4h, v1\.4h, v2\.4h, #0
** ret
*/
TEST_UNIFORM_TERNARY (vcmla_f16, float16x4_t)

/*
** test_vcmlaq_f16:
** fcmla	v0\.8h, v1\.8h, v2\.8h, #0
** ret
*/
TEST_UNIFORM_TERNARY (vcmlaq_f16, float16x8_t)

/*
** test_vcmla_lane_f16_0:
** fcmla	v0\.4h, v1\.4h, v2\.h\[0\], #0
** ret
*/
TEST_TERNARY_N (vcmla_lane_f16, float16x4_t, float16x4_t, float16x4_t, float16x4_t, 0)

/*
** test_vcmla_lane_f16_1:
** fcmla	v0\.4h, v1\.4h, v2\.h\[1\], #0
** ret
*/
TEST_TERNARY_N (vcmla_lane_f16, float16x4_t, float16x4_t, float16x4_t, float16x4_t, 1)

/*
** test_vcmla_laneq_f16_0:
** fcmla	v0\.4h, v1\.4h, v2\.h\[0\], #0
** ret
*/
TEST_TERNARY_N (vcmla_laneq_f16, float16x4_t, float16x4_t, float16x4_t, float16x8_t, 0)

/*
** test_vcmla_laneq_f16_1:
** fcmla	v0\.4h, v1\.4h, v2\.h\[1\], #0
** ret
*/
TEST_TERNARY_N (vcmla_laneq_f16, float16x4_t, float16x4_t, float16x4_t, float16x8_t, 1)

/*
** test_vcmla_laneq_f16_2:
** dup	d2, v2\.d\[1\]
** fcmla	v0\.4h, v1\.4h, v2\.h\[0\], #0
** ret
*/
TEST_TERNARY_N (vcmla_laneq_f16, float16x4_t, float16x4_t, float16x4_t, float16x8_t, 2)

/*
** test_vcmla_laneq_f16_3:
** dup	d2, v2\.d\[1\]
** fcmla	v0\.4h, v1\.4h, v2\.h\[1\], #0
** ret
*/
TEST_TERNARY_N (vcmla_laneq_f16, float16x4_t, float16x4_t, float16x4_t, float16x8_t, 3)

/*
** test_vcmlaq_lane_f16_0:
** fcmla	v0\.8h, v1\.8h, v2\.h\[0\], #0
** ret
*/
TEST_TERNARY_N (vcmlaq_lane_f16, float16x8_t, float16x8_t, float16x8_t, float16x4_t, 0)

/*
** test_vcmlaq_lane_f16_1:
** fcmla	v0\.8h, v1\.8h, v2\.h\[1\], #0
** ret
*/
TEST_TERNARY_N (vcmlaq_lane_f16, float16x8_t, float16x8_t, float16x8_t, float16x4_t, 1)

/*
** test_vcmlaq_laneq_f16_0:
** fcmla	v0\.8h, v1\.8h, v2\.h\[0\], #0
** ret
*/
TEST_TERNARY_N (vcmlaq_laneq_f16, float16x8_t, float16x8_t, float16x8_t, float16x8_t, 0)

/*
** test_vcmlaq_laneq_f16_1:
** fcmla	v0\.8h, v1\.8h, v2\.h\[1\], #0
** ret
*/
TEST_TERNARY_N (vcmlaq_laneq_f16, float16x8_t, float16x8_t, float16x8_t, float16x8_t, 1)

/*
** test_vcmlaq_laneq_f16_2:
** fcmla	v0\.8h, v1\.8h, v2\.h\[2\], #0
** ret
*/
TEST_TERNARY_N (vcmlaq_laneq_f16, float16x8_t, float16x8_t, float16x8_t, float16x8_t, 2)

/*
** test_vcmlaq_laneq_f16_3:
** fcmla	v0\.8h, v1\.8h, v2\.h\[3\], #0
** ret
*/
TEST_TERNARY_N (vcmlaq_laneq_f16, float16x8_t, float16x8_t, float16x8_t, float16x8_t, 3)

/*
** test_vcmla_f32:
** fcmla	v0\.2s, v1\.2s, v2\.2s, #0
** ret
*/
TEST_UNIFORM_TERNARY (vcmla_f32, float32x2_t)

/*
** test_vcmlaq_f32:
** fcmla	v0\.4s, v1\.4s, v2\.4s, #0
** ret
*/
TEST_UNIFORM_TERNARY (vcmlaq_f32, float32x4_t)

/*
** test_vcmla_lane_f32_0:
** fcmla	v0\.2s, v1\.2s, v2\.2s, #0
** ret
*/
TEST_TERNARY_N (vcmla_lane_f32, float32x2_t, float32x2_t, float32x2_t, float32x2_t, 0)

/*
** test_vcmla_laneq_f32_0:
** fcmla	v0\.2s, v1\.2s, v2\.2s, #0
** ret
*/
TEST_TERNARY_N (vcmla_laneq_f32, float32x2_t, float32x2_t, float32x2_t, float32x4_t, 0)

/*
** test_vcmla_laneq_f32_1:
** dup	d2, v2\.d\[1\]
** fcmla	v0\.2s, v1\.2s, v2\.2s, #0
** ret
*/
TEST_TERNARY_N (vcmla_laneq_f32, float32x2_t, float32x2_t, float32x2_t, float32x4_t, 1)

/*
** test_vcmlaq_lane_f32_0:
** fcmla	v0\.4s, v1\.4s, v2\.s\[0\], #0
** ret
*/
TEST_TERNARY_N (vcmlaq_lane_f32, float32x4_t, float32x4_t, float32x4_t, float32x2_t, 0)

/*
** test_vcmlaq_laneq_f32_0:
** fcmla	v0\.4s, v1\.4s, v2\.s\[0\], #0
** ret
*/
TEST_TERNARY_N (vcmlaq_laneq_f32, float32x4_t, float32x4_t, float32x4_t, float32x4_t, 0)

/*
** test_vcmlaq_laneq_f32_1:
** fcmla	v0\.4s, v1\.4s, v2\.s\[1\], #0
** ret
*/
TEST_TERNARY_N (vcmlaq_laneq_f32, float32x4_t, float32x4_t, float32x4_t, float32x4_t, 1)

/*
** test_vcmlaq_f64:
** fcmla	v0\.2d, v1\.2d, v2\.2d, #0
** ret
*/
TEST_UNIFORM_TERNARY (vcmlaq_f64, float64x2_t)

/*
** test_vcmla_rot90_f16:
** fcmla	v0\.4h, v1\.4h, v2\.4h, #90
** ret
*/
TEST_UNIFORM_TERNARY (vcmla_rot90_f16, float16x4_t)

/*
** test_vcmlaq_rot90_f16:
** fcmla	v0\.8h, v1\.8h, v2\.8h, #90
** ret
*/
TEST_UNIFORM_TERNARY (vcmlaq_rot90_f16, float16x8_t)

/*
** test_vcmla_rot90_lane_f16_0:
** fcmla	v0\.4h, v1\.4h, v2\.h\[0\], #90
** ret
*/
TEST_TERNARY_N (vcmla_rot90_lane_f16, float16x4_t, float16x4_t, float16x4_t, float16x4_t, 0)

/*
** test_vcmla_rot90_lane_f16_1:
** fcmla	v0\.4h, v1\.4h, v2\.h\[1\], #90
** ret
*/
TEST_TERNARY_N (vcmla_rot90_lane_f16, float16x4_t, float16x4_t, float16x4_t, float16x4_t, 1)

/*
** test_vcmla_rot90_laneq_f16_0:
** fcmla	v0\.4h, v1\.4h, v2\.h\[0\], #90
** ret
*/
TEST_TERNARY_N (vcmla_rot90_laneq_f16, float16x4_t, float16x4_t, float16x4_t, float16x8_t, 0)

/*
** test_vcmla_rot90_laneq_f16_1:
** fcmla	v0\.4h, v1\.4h, v2\.h\[1\], #90
** ret
*/
TEST_TERNARY_N (vcmla_rot90_laneq_f16, float16x4_t, float16x4_t, float16x4_t, float16x8_t, 1)

/*
** test_vcmla_rot90_laneq_f16_2:
** dup	d2, v2\.d\[1\]
** fcmla	v0\.4h, v1\.4h, v2\.h\[0\], #90
** ret
*/
TEST_TERNARY_N (vcmla_rot90_laneq_f16, float16x4_t, float16x4_t, float16x4_t, float16x8_t, 2)

/*
** test_vcmla_rot90_laneq_f16_3:
** dup	d2, v2\.d\[1\]
** fcmla	v0\.4h, v1\.4h, v2\.h\[1\], #90
** ret
*/
TEST_TERNARY_N (vcmla_rot90_laneq_f16, float16x4_t, float16x4_t, float16x4_t, float16x8_t, 3)

/*
** test_vcmlaq_rot90_lane_f16_0:
** fcmla	v0\.8h, v1\.8h, v2\.h\[0\], #90
** ret
*/
TEST_TERNARY_N (vcmlaq_rot90_lane_f16, float16x8_t, float16x8_t, float16x8_t, float16x4_t, 0)

/*
** test_vcmlaq_rot90_lane_f16_1:
** fcmla	v0\.8h, v1\.8h, v2\.h\[1\], #90
** ret
*/
TEST_TERNARY_N (vcmlaq_rot90_lane_f16, float16x8_t, float16x8_t, float16x8_t, float16x4_t, 1)

/*
** test_vcmlaq_rot90_laneq_f16_0:
** fcmla	v0\.8h, v1\.8h, v2\.h\[0\], #90
** ret
*/
TEST_TERNARY_N (vcmlaq_rot90_laneq_f16, float16x8_t, float16x8_t, float16x8_t, float16x8_t, 0)

/*
** test_vcmlaq_rot90_laneq_f16_1:
** fcmla	v0\.8h, v1\.8h, v2\.h\[1\], #90
** ret
*/
TEST_TERNARY_N (vcmlaq_rot90_laneq_f16, float16x8_t, float16x8_t, float16x8_t, float16x8_t, 1)

/*
** test_vcmlaq_rot90_laneq_f16_2:
** fcmla	v0\.8h, v1\.8h, v2\.h\[2\], #90
** ret
*/
TEST_TERNARY_N (vcmlaq_rot90_laneq_f16, float16x8_t, float16x8_t, float16x8_t, float16x8_t, 2)

/*
** test_vcmlaq_rot90_laneq_f16_3:
** fcmla	v0\.8h, v1\.8h, v2\.h\[3\], #90
** ret
*/
TEST_TERNARY_N (vcmlaq_rot90_laneq_f16, float16x8_t, float16x8_t, float16x8_t, float16x8_t, 3)

/*
** test_vcmla_rot90_f32:
** fcmla	v0\.2s, v1\.2s, v2\.2s, #90
** ret
*/
TEST_UNIFORM_TERNARY (vcmla_rot90_f32, float32x2_t)

/*
** test_vcmlaq_rot90_f32:
** fcmla	v0\.4s, v1\.4s, v2\.4s, #90
** ret
*/
TEST_UNIFORM_TERNARY (vcmlaq_rot90_f32, float32x4_t)

/*
** test_vcmla_rot90_lane_f32_0:
** fcmla	v0\.2s, v1\.2s, v2\.2s, #90
** ret
*/
TEST_TERNARY_N (vcmla_rot90_lane_f32, float32x2_t, float32x2_t, float32x2_t, float32x2_t, 0)

/*
** test_vcmla_rot90_laneq_f32_0:
** fcmla	v0\.2s, v1\.2s, v2\.2s, #90
** ret
*/
TEST_TERNARY_N (vcmla_rot90_laneq_f32, float32x2_t, float32x2_t, float32x2_t, float32x4_t, 0)

/*
** test_vcmla_rot90_laneq_f32_1:
** dup	d2, v2\.d\[1\]
** fcmla	v0\.2s, v1\.2s, v2\.2s, #90
** ret
*/
TEST_TERNARY_N (vcmla_rot90_laneq_f32, float32x2_t, float32x2_t, float32x2_t, float32x4_t, 1)

/*
** test_vcmlaq_rot90_lane_f32_0:
** fcmla	v0\.4s, v1\.4s, v2\.s\[0\], #90
** ret
*/
TEST_TERNARY_N (vcmlaq_rot90_lane_f32, float32x4_t, float32x4_t, float32x4_t, float32x2_t, 0)

/*
** test_vcmlaq_rot90_laneq_f32_0:
** fcmla	v0\.4s, v1\.4s, v2\.s\[0\], #90
** ret
*/
TEST_TERNARY_N (vcmlaq_rot90_laneq_f32, float32x4_t, float32x4_t, float32x4_t, float32x4_t, 0)

/*
** test_vcmlaq_rot90_laneq_f32_1:
** fcmla	v0\.4s, v1\.4s, v2\.s\[1\], #90
** ret
*/
TEST_TERNARY_N (vcmlaq_rot90_laneq_f32, float32x4_t, float32x4_t, float32x4_t, float32x4_t, 1)

/*
** test_vcmlaq_rot90_f64:
** fcmla	v0\.2d, v1\.2d, v2\.2d, #90
** ret
*/
TEST_UNIFORM_TERNARY (vcmlaq_rot90_f64, float64x2_t)

/*
** test_vcmla_rot180_f16:
** fcmla	v0\.4h, v1\.4h, v2\.4h, #180
** ret
*/
TEST_UNIFORM_TERNARY (vcmla_rot180_f16, float16x4_t)

/*
** test_vcmlaq_rot180_f16:
** fcmla	v0\.8h, v1\.8h, v2\.8h, #180
** ret
*/
TEST_UNIFORM_TERNARY (vcmlaq_rot180_f16, float16x8_t)

/*
** test_vcmla_rot180_lane_f16_0:
** fcmla	v0\.4h, v1\.4h, v2\.h\[0\], #180
** ret
*/
TEST_TERNARY_N (vcmla_rot180_lane_f16, float16x4_t, float16x4_t, float16x4_t, float16x4_t, 0)

/*
** test_vcmla_rot180_lane_f16_1:
** fcmla	v0\.4h, v1\.4h, v2\.h\[1\], #180
** ret
*/
TEST_TERNARY_N (vcmla_rot180_lane_f16, float16x4_t, float16x4_t, float16x4_t, float16x4_t, 1)

/*
** test_vcmla_rot180_laneq_f16_0:
** fcmla	v0\.4h, v1\.4h, v2\.h\[0\], #180
** ret
*/
TEST_TERNARY_N (vcmla_rot180_laneq_f16, float16x4_t, float16x4_t, float16x4_t, float16x8_t, 0)

/*
** test_vcmla_rot180_laneq_f16_1:
** fcmla	v0\.4h, v1\.4h, v2\.h\[1\], #180
** ret
*/
TEST_TERNARY_N (vcmla_rot180_laneq_f16, float16x4_t, float16x4_t, float16x4_t, float16x8_t, 1)

/*
** test_vcmla_rot180_laneq_f16_2:
** dup	d2, v2\.d\[1\]
** fcmla	v0\.4h, v1\.4h, v2\.h\[0\], #180
** ret
*/
TEST_TERNARY_N (vcmla_rot180_laneq_f16, float16x4_t, float16x4_t, float16x4_t, float16x8_t, 2)

/*
** test_vcmla_rot180_laneq_f16_3:
** dup	d2, v2\.d\[1\]
** fcmla	v0\.4h, v1\.4h, v2\.h\[1\], #180
** ret
*/
TEST_TERNARY_N (vcmla_rot180_laneq_f16, float16x4_t, float16x4_t, float16x4_t, float16x8_t, 3)

/*
** test_vcmlaq_rot180_lane_f16_0:
** fcmla	v0\.8h, v1\.8h, v2\.h\[0\], #180
** ret
*/
TEST_TERNARY_N (vcmlaq_rot180_lane_f16, float16x8_t, float16x8_t, float16x8_t, float16x4_t, 0)

/*
** test_vcmlaq_rot180_lane_f16_1:
** fcmla	v0\.8h, v1\.8h, v2\.h\[1\], #180
** ret
*/
TEST_TERNARY_N (vcmlaq_rot180_lane_f16, float16x8_t, float16x8_t, float16x8_t, float16x4_t, 1)

/*
** test_vcmlaq_rot180_laneq_f16_0:
** fcmla	v0\.8h, v1\.8h, v2\.h\[0\], #180
** ret
*/
TEST_TERNARY_N (vcmlaq_rot180_laneq_f16, float16x8_t, float16x8_t, float16x8_t, float16x8_t, 0)

/*
** test_vcmlaq_rot180_laneq_f16_1:
** fcmla	v0\.8h, v1\.8h, v2\.h\[1\], #180
** ret
*/
TEST_TERNARY_N (vcmlaq_rot180_laneq_f16, float16x8_t, float16x8_t, float16x8_t, float16x8_t, 1)

/*
** test_vcmlaq_rot180_laneq_f16_2:
** fcmla	v0\.8h, v1\.8h, v2\.h\[2\], #180
** ret
*/
TEST_TERNARY_N (vcmlaq_rot180_laneq_f16, float16x8_t, float16x8_t, float16x8_t, float16x8_t, 2)

/*
** test_vcmlaq_rot180_laneq_f16_3:
** fcmla	v0\.8h, v1\.8h, v2\.h\[3\], #180
** ret
*/
TEST_TERNARY_N (vcmlaq_rot180_laneq_f16, float16x8_t, float16x8_t, float16x8_t, float16x8_t, 3)

/*
** test_vcmla_rot180_f32:
** fcmla	v0\.2s, v1\.2s, v2\.2s, #180
** ret
*/
TEST_UNIFORM_TERNARY (vcmla_rot180_f32, float32x2_t)

/*
** test_vcmlaq_rot180_f32:
** fcmla	v0\.4s, v1\.4s, v2\.4s, #180
** ret
*/
TEST_UNIFORM_TERNARY (vcmlaq_rot180_f32, float32x4_t)

/*
** test_vcmla_rot180_lane_f32_0:
** fcmla	v0\.2s, v1\.2s, v2\.2s, #180
** ret
*/
TEST_TERNARY_N (vcmla_rot180_lane_f32, float32x2_t, float32x2_t, float32x2_t, float32x2_t, 0)

/*
** test_vcmla_rot180_laneq_f32_0:
** fcmla	v0\.2s, v1\.2s, v2\.2s, #180
** ret
*/
TEST_TERNARY_N (vcmla_rot180_laneq_f32, float32x2_t, float32x2_t, float32x2_t, float32x4_t, 0)

/*
** test_vcmla_rot180_laneq_f32_1:
** dup	d2, v2\.d\[1\]
** fcmla	v0\.2s, v1\.2s, v2\.2s, #180
** ret
*/
TEST_TERNARY_N (vcmla_rot180_laneq_f32, float32x2_t, float32x2_t, float32x2_t, float32x4_t, 1)

/*
** test_vcmlaq_rot180_lane_f32_0:
** fcmla	v0\.4s, v1\.4s, v2\.s\[0\], #180
** ret
*/
TEST_TERNARY_N (vcmlaq_rot180_lane_f32, float32x4_t, float32x4_t, float32x4_t, float32x2_t, 0)

/*
** test_vcmlaq_rot180_laneq_f32_0:
** fcmla	v0\.4s, v1\.4s, v2\.s\[0\], #180
** ret
*/
TEST_TERNARY_N (vcmlaq_rot180_laneq_f32, float32x4_t, float32x4_t, float32x4_t, float32x4_t, 0)

/*
** test_vcmlaq_rot180_laneq_f32_1:
** fcmla	v0\.4s, v1\.4s, v2\.s\[1\], #180
** ret
*/
TEST_TERNARY_N (vcmlaq_rot180_laneq_f32, float32x4_t, float32x4_t, float32x4_t, float32x4_t, 1)

/*
** test_vcmlaq_rot180_f64:
** fcmla	v0\.2d, v1\.2d, v2\.2d, #180
** ret
*/
TEST_UNIFORM_TERNARY (vcmlaq_rot180_f64, float64x2_t)

/*
** test_vcmla_rot270_f16:
** fcmla	v0\.4h, v1\.4h, v2\.4h, #270
** ret
*/
TEST_UNIFORM_TERNARY (vcmla_rot270_f16, float16x4_t)

/*
** test_vcmlaq_rot270_f16:
** fcmla	v0\.8h, v1\.8h, v2\.8h, #270
** ret
*/
TEST_UNIFORM_TERNARY (vcmlaq_rot270_f16, float16x8_t)

/*
** test_vcmla_rot270_lane_f16_0:
** fcmla	v0\.4h, v1\.4h, v2\.h\[0\], #270
** ret
*/
TEST_TERNARY_N (vcmla_rot270_lane_f16, float16x4_t, float16x4_t, float16x4_t, float16x4_t, 0)

/*
** test_vcmla_rot270_lane_f16_1:
** fcmla	v0\.4h, v1\.4h, v2\.h\[1\], #270
** ret
*/
TEST_TERNARY_N (vcmla_rot270_lane_f16, float16x4_t, float16x4_t, float16x4_t, float16x4_t, 1)

/*
** test_vcmla_rot270_laneq_f16_0:
** fcmla	v0\.4h, v1\.4h, v2\.h\[0\], #270
** ret
*/
TEST_TERNARY_N (vcmla_rot270_laneq_f16, float16x4_t, float16x4_t, float16x4_t, float16x8_t, 0)

/*
** test_vcmla_rot270_laneq_f16_1:
** fcmla	v0\.4h, v1\.4h, v2\.h\[1\], #270
** ret
*/
TEST_TERNARY_N (vcmla_rot270_laneq_f16, float16x4_t, float16x4_t, float16x4_t, float16x8_t, 1)

/*
** test_vcmla_rot270_laneq_f16_2:
** dup	d2, v2\.d\[1\]
** fcmla	v0\.4h, v1\.4h, v2\.h\[0\], #270
** ret
*/
TEST_TERNARY_N (vcmla_rot270_laneq_f16, float16x4_t, float16x4_t, float16x4_t, float16x8_t, 2)

/*
** test_vcmla_rot270_laneq_f16_3:
** dup	d2, v2\.d\[1\]
** fcmla	v0\.4h, v1\.4h, v2\.h\[1\], #270
** ret
*/
TEST_TERNARY_N (vcmla_rot270_laneq_f16, float16x4_t, float16x4_t, float16x4_t, float16x8_t, 3)

/*
** test_vcmlaq_rot270_lane_f16_0:
** fcmla	v0\.8h, v1\.8h, v2\.h\[0\], #270
** ret
*/
TEST_TERNARY_N (vcmlaq_rot270_lane_f16, float16x8_t, float16x8_t, float16x8_t, float16x4_t, 0)

/*
** test_vcmlaq_rot270_lane_f16_1:
** fcmla	v0\.8h, v1\.8h, v2\.h\[1\], #270
** ret
*/
TEST_TERNARY_N (vcmlaq_rot270_lane_f16, float16x8_t, float16x8_t, float16x8_t, float16x4_t, 1)

/*
** test_vcmlaq_rot270_laneq_f16_0:
** fcmla	v0\.8h, v1\.8h, v2\.h\[0\], #270
** ret
*/
TEST_TERNARY_N (vcmlaq_rot270_laneq_f16, float16x8_t, float16x8_t, float16x8_t, float16x8_t, 0)

/*
** test_vcmlaq_rot270_laneq_f16_1:
** fcmla	v0\.8h, v1\.8h, v2\.h\[1\], #270
** ret
*/
TEST_TERNARY_N (vcmlaq_rot270_laneq_f16, float16x8_t, float16x8_t, float16x8_t, float16x8_t, 1)

/*
** test_vcmlaq_rot270_laneq_f16_2:
** fcmla	v0\.8h, v1\.8h, v2\.h\[2\], #270
** ret
*/
TEST_TERNARY_N (vcmlaq_rot270_laneq_f16, float16x8_t, float16x8_t, float16x8_t, float16x8_t, 2)

/*
** test_vcmlaq_rot270_laneq_f16_3:
** fcmla	v0\.8h, v1\.8h, v2\.h\[3\], #270
** ret
*/
TEST_TERNARY_N (vcmlaq_rot270_laneq_f16, float16x8_t, float16x8_t, float16x8_t, float16x8_t, 3)

/*
** test_vcmla_rot270_f32:
** fcmla	v0\.2s, v1\.2s, v2\.2s, #270
** ret
*/
TEST_UNIFORM_TERNARY (vcmla_rot270_f32, float32x2_t)

/*
** test_vcmlaq_rot270_f32:
** fcmla	v0\.4s, v1\.4s, v2\.4s, #270
** ret
*/
TEST_UNIFORM_TERNARY (vcmlaq_rot270_f32, float32x4_t)

/*
** test_vcmla_rot270_lane_f32_0:
** fcmla	v0\.2s, v1\.2s, v2\.2s, #270
** ret
*/
TEST_TERNARY_N (vcmla_rot270_lane_f32, float32x2_t, float32x2_t, float32x2_t, float32x2_t, 0)

/*
** test_vcmla_rot270_laneq_f32_0:
** fcmla	v0\.2s, v1\.2s, v2\.2s, #270
** ret
*/
TEST_TERNARY_N (vcmla_rot270_laneq_f32, float32x2_t, float32x2_t, float32x2_t, float32x4_t, 0)

/*
** test_vcmla_rot270_laneq_f32_1:
** dup	d2, v2\.d\[1\]
** fcmla	v0\.2s, v1\.2s, v2\.2s, #270
** ret
*/
TEST_TERNARY_N (vcmla_rot270_laneq_f32, float32x2_t, float32x2_t, float32x2_t, float32x4_t, 1)

/*
** test_vcmlaq_rot270_lane_f32_0:
** fcmla	v0\.4s, v1\.4s, v2\.s\[0\], #270
** ret
*/
TEST_TERNARY_N (vcmlaq_rot270_lane_f32, float32x4_t, float32x4_t, float32x4_t, float32x2_t, 0)

/*
** test_vcmlaq_rot270_laneq_f32_0:
** fcmla	v0\.4s, v1\.4s, v2\.s\[0\], #270
** ret
*/
TEST_TERNARY_N (vcmlaq_rot270_laneq_f32, float32x4_t, float32x4_t, float32x4_t, float32x4_t, 0)

/*
** test_vcmlaq_rot270_laneq_f32_1:
** fcmla	v0\.4s, v1\.4s, v2\.s\[1\], #270
** ret
*/
TEST_TERNARY_N (vcmlaq_rot270_laneq_f32, float32x4_t, float32x4_t, float32x4_t, float32x4_t, 1)

/*
** test_vcmlaq_rot270_f64:
** fcmla	v0\.2d, v1\.2d, v2\.2d, #270
** ret
*/
TEST_UNIFORM_TERNARY (vcmlaq_rot270_f64, float64x2_t)
