/* { dg-do compile } */
/* { dg-require-effective-target aarch64_mbig_endian } */
/* Avoid a dependence on big-endian C library headers.  */
/* { dg-options "-O2 -mbig-endian -ffreestanding" } */
/* { dg-final { check-function-bodies "**" "" } } */

#include "arm_neon_test.h"

/* The index selects the same group of bytes on both endiannesses, so
   these are the instructions that the little-endian test expects too.  */

/*
** test_vdot_lane_u32_1:
** udot	v0\.2s, v1\.8b, v2\.4b\[1\]
** ret
*/
TEST_TERNARY_N (vdot_lane_u32, uint32x2_t, uint32x2_t, uint8x8_t, uint8x8_t, 1)

/*
** test_vdotq_laneq_u32_3:
** udot	v0\.4s, v1\.16b, v2\.4b\[3\]
** ret
*/
TEST_TERNARY_N (vdotq_laneq_u32, uint32x4_t, uint32x4_t, uint8x16_t, uint8x16_t, 3)

/*
** test_vdotq_laneq_s32_3:
** sdot	v0\.4s, v1\.16b, v2\.4b\[3\]
** ret
*/
TEST_TERNARY_N (vdotq_laneq_s32, int32x4_t, int32x4_t, int8x16_t, int8x16_t, 3)

/*
** test_vusdot_lane_s32_1:
** usdot	v0\.2s, v1\.8b, v2\.4b\[1\]
** ret
*/
TEST_TERNARY_N (vusdot_lane_s32, int32x2_t, int32x2_t, uint8x8_t, int8x8_t, 1)

/*
** test_vusdotq_laneq_s32_3:
** usdot	v0\.4s, v1\.16b, v2\.4b\[3\]
** ret
*/
TEST_TERNARY_N (vusdotq_laneq_s32, int32x4_t, int32x4_t, uint8x16_t, int8x16_t, 3)

/*
** test_vsudotq_lane_s32_1:
** sudot	v0\.4s, v1\.16b, v2\.4b\[1\]
** ret
*/
TEST_TERNARY_N (vsudotq_lane_s32, int32x4_t, int32x4_t, int8x16_t, uint8x8_t, 1)

/*
** test_vdot_lane_f32_f16_1:
** fdot	v0\.2s, v1\.4h, v2\.2h\[1\]
** ret
*/
TEST_TERNARY_N (vdot_lane_f32_f16, float32x2_t, float32x2_t, float16x4_t, float16x4_t, 1)

/*
** test_vdotq_laneq_f32_f16_3:
** fdot	v0\.4s, v1\.8h, v2\.2h\[3\]
** ret
*/
TEST_TERNARY_N (vdotq_laneq_f32_f16, float32x4_t, float32x4_t, float16x8_t, float16x8_t, 3)
