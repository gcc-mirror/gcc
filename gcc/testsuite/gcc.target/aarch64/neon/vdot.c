/* { dg-do compile } */
/* { dg-final { check-function-bodies "**" "" } } */

#include "arm_neon_test.h"

/*
** test_vdot_u32:
** udot	v0\.2s, v1\.8b, v2\.8b
** ret
*/
TEST_TERNARY (vdot_u32, uint32x2_t, uint32x2_t, uint8x8_t, uint8x8_t)

/*
** test_vdotq_u32:
** udot	v0\.4s, v1\.16b, v2\.16b
** ret
*/
TEST_TERNARY (vdotq_u32, uint32x4_t, uint32x4_t, uint8x16_t, uint8x16_t)

/*
** test_vdot_s32:
** sdot	v0\.2s, v1\.8b, v2\.8b
** ret
*/
TEST_TERNARY (vdot_s32, int32x2_t, int32x2_t, int8x8_t, int8x8_t)

/*
** test_vdotq_s32:
** sdot	v0\.4s, v1\.16b, v2\.16b
** ret
*/
TEST_TERNARY (vdotq_s32, int32x4_t, int32x4_t, int8x16_t, int8x16_t)

/*
** test_vdot_lane_u32_1:
** udot	v0\.2s, v1\.8b, v2\.4b\[1\]
** ret
*/
TEST_TERNARY_N (vdot_lane_u32, uint32x2_t, uint32x2_t, uint8x8_t, uint8x8_t, 1)

/*
** test_vdot_laneq_u32_3:
** udot	v0\.2s, v1\.8b, v2\.4b\[3\]
** ret
*/
TEST_TERNARY_N (vdot_laneq_u32, uint32x2_t, uint32x2_t, uint8x8_t, uint8x16_t, 3)

/*
** test_vdotq_lane_u32_1:
** udot	v0\.4s, v1\.16b, v2\.4b\[1\]
** ret
*/
TEST_TERNARY_N (vdotq_lane_u32, uint32x4_t, uint32x4_t, uint8x16_t, uint8x8_t, 1)

/*
** test_vdotq_laneq_u32_3:
** udot	v0\.4s, v1\.16b, v2\.4b\[3\]
** ret
*/
TEST_TERNARY_N (vdotq_laneq_u32, uint32x4_t, uint32x4_t, uint8x16_t, uint8x16_t, 3)

/*
** test_vdot_lane_s32_1:
** sdot	v0\.2s, v1\.8b, v2\.4b\[1\]
** ret
*/
TEST_TERNARY_N (vdot_lane_s32, int32x2_t, int32x2_t, int8x8_t, int8x8_t, 1)

/*
** test_vdotq_laneq_s32_3:
** sdot	v0\.4s, v1\.16b, v2\.4b\[3\]
** ret
*/
TEST_TERNARY_N (vdotq_laneq_s32, int32x4_t, int32x4_t, int8x16_t, int8x16_t, 3)

/*
** test_vusdot_s32:
** usdot	v0\.2s, v1\.8b, v2\.8b
** ret
*/
TEST_TERNARY (vusdot_s32, int32x2_t, int32x2_t, uint8x8_t, int8x8_t)

/*
** test_vusdotq_s32:
** usdot	v0\.4s, v1\.16b, v2\.16b
** ret
*/
TEST_TERNARY (vusdotq_s32, int32x4_t, int32x4_t, uint8x16_t, int8x16_t)

/*
** test_vusdot_lane_s32_1:
** usdot	v0\.2s, v1\.8b, v2\.4b\[1\]
** ret
*/
TEST_TERNARY_N (vusdot_lane_s32, int32x2_t, int32x2_t, uint8x8_t, int8x8_t, 1)

/*
** test_vusdot_laneq_s32_3:
** usdot	v0\.2s, v1\.8b, v2\.4b\[3\]
** ret
*/
TEST_TERNARY_N (vusdot_laneq_s32, int32x2_t, int32x2_t, uint8x8_t, int8x16_t, 3)

/*
** test_vusdotq_lane_s32_1:
** usdot	v0\.4s, v1\.16b, v2\.4b\[1\]
** ret
*/
TEST_TERNARY_N (vusdotq_lane_s32, int32x4_t, int32x4_t, uint8x16_t, int8x8_t, 1)

/*
** test_vusdotq_laneq_s32_3:
** usdot	v0\.4s, v1\.16b, v2\.4b\[3\]
** ret
*/
TEST_TERNARY_N (vusdotq_laneq_s32, int32x4_t, int32x4_t, uint8x16_t, int8x16_t, 3)

/*
** test_vsudot_lane_s32_1:
** sudot	v0\.2s, v1\.8b, v2\.4b\[1\]
** ret
*/
TEST_TERNARY_N (vsudot_lane_s32, int32x2_t, int32x2_t, int8x8_t, uint8x8_t, 1)

/*
** test_vsudot_laneq_s32_3:
** sudot	v0\.2s, v1\.8b, v2\.4b\[3\]
** ret
*/
TEST_TERNARY_N (vsudot_laneq_s32, int32x2_t, int32x2_t, int8x8_t, uint8x16_t, 3)

/*
** test_vsudotq_lane_s32_1:
** sudot	v0\.4s, v1\.16b, v2\.4b\[1\]
** ret
*/
TEST_TERNARY_N (vsudotq_lane_s32, int32x4_t, int32x4_t, int8x16_t, uint8x8_t, 1)

/*
** test_vsudotq_laneq_s32_3:
** sudot	v0\.4s, v1\.16b, v2\.4b\[3\]
** ret
*/
TEST_TERNARY_N (vsudotq_laneq_s32, int32x4_t, int32x4_t, int8x16_t, uint8x16_t, 3)

/*
** test_vdot_f32_f16:
** fdot	v0\.2s, v1\.4h, v2\.4h
** ret
*/
TEST_TERNARY (vdot_f32_f16, float32x2_t, float32x2_t, float16x4_t, float16x4_t)

/*
** test_vdotq_f32_f16:
** fdot	v0\.4s, v1\.8h, v2\.8h
** ret
*/
TEST_TERNARY (vdotq_f32_f16, float32x4_t, float32x4_t, float16x8_t, float16x8_t)

/*
** test_vdot_lane_f32_f16_1:
** fdot	v0\.2s, v1\.4h, v2\.2h\[1\]
** ret
*/
TEST_TERNARY_N (vdot_lane_f32_f16, float32x2_t, float32x2_t, float16x4_t, float16x4_t, 1)

/*
** test_vdot_laneq_f32_f16_3:
** fdot	v0\.2s, v1\.4h, v2\.2h\[3\]
** ret
*/
TEST_TERNARY_N (vdot_laneq_f32_f16, float32x2_t, float32x2_t, float16x4_t, float16x8_t, 3)

/*
** test_vdotq_lane_f32_f16_1:
** fdot	v0\.4s, v1\.8h, v2\.2h\[1\]
** ret
*/
TEST_TERNARY_N (vdotq_lane_f32_f16, float32x4_t, float32x4_t, float16x8_t, float16x4_t, 1)

/*
** test_vdotq_laneq_f32_f16_3:
** fdot	v0\.4s, v1\.8h, v2\.2h\[3\]
** ret
*/
TEST_TERNARY_N (vdotq_laneq_f32_f16, float32x4_t, float32x4_t, float16x8_t, float16x8_t, 3)
