/* { dg-do compile } */
/* { dg-final { check-function-bodies "**" "" } } */

#include "arm_neon_test.h"

/*
** test_vqrdmulh_s16:
** sqrdmulh	v0\.4h, v0\.4h, v1\.4h
** ret
*/
TEST_BINARY (vqrdmulh_s16, int16x4_t, int16x4_t, int16x4_t)

/*
** test_vqrdmulhq_s16:
** sqrdmulh	v0\.8h, v0\.8h, v1\.8h
** ret
*/
TEST_BINARY (vqrdmulhq_s16, int16x8_t, int16x8_t, int16x8_t)

/*
** test_vqrdmulh_n_s16:
** dup	v([0-9]+)\.4h, w0
** sqrdmulh	v0\.4h, v0\.4h, v\1\.h\[0\]
** ret
*/
TEST_BINARY (vqrdmulh_n_s16, int16x4_t, int16x4_t, int16_t)

/*
** test_vqrdmulhq_n_s16:
** dup	v([0-9]+)\.4h, w0
** sqrdmulh	v0\.8h, v0\.8h, v\1\.h\[0\]
** ret
*/
TEST_BINARY (vqrdmulhq_n_s16, int16x8_t, int16x8_t, int16_t)

/*
** test_vqrdmulh_lane_s16_3:
** sqrdmulh	v0\.4h, v0\.4h, v1\.h\[3\]
** ret
*/
TEST_BINARY_N (vqrdmulh_lane_s16, int16x4_t, int16x4_t, int16x4_t, 3)

/*
** test_vqrdmulhq_lane_s16_3:
** sqrdmulh	v0\.8h, v0\.8h, v1\.h\[3\]
** ret
*/
TEST_BINARY_N (vqrdmulhq_lane_s16, int16x8_t, int16x8_t, int16x4_t, 3)

/*
** test_vqrdmulh_laneq_s16_7:
** sqrdmulh	v0\.4h, v0\.4h, v1\.h\[7\]
** ret
*/
TEST_BINARY_N (vqrdmulh_laneq_s16, int16x4_t, int16x4_t, int16x8_t, 7)

/*
** test_vqrdmulhq_laneq_s16_7:
** sqrdmulh	v0\.8h, v0\.8h, v1\.h\[7\]
** ret
*/
TEST_BINARY_N (vqrdmulhq_laneq_s16, int16x8_t, int16x8_t, int16x8_t, 7)

/*
** test_vqrdmulhh_s16:
** dup	v([0-9]+)\.4h, w0
** dup	v([0-9]+)\.4h, w1
** sqrdmulh	h\1, h\1, h\2
** umov	w0, v\1\.h\[0\]
** ret
*/
TEST_BINARY (vqrdmulhh_s16, int16_t, int16_t, int16_t)

/*
** test_vqrdmulhh_lane_s16_3:
** dup	v([0-9]+)\.4h, w0
** sqrdmulh	h\1, h\1, v0\.h\[3\]
** umov	w0, v\1\.h\[0\]
** ret
*/
TEST_BINARY_N (vqrdmulhh_lane_s16, int16_t, int16_t, int16x4_t, 3)

/*
** test_vqrdmulhh_laneq_s16_7:
** dup	v([0-9]+)\.4h, w0
** sqrdmulh	h\1, h\1, v0\.h\[7\]
** umov	w0, v\1\.h\[0\]
** ret
*/
TEST_BINARY_N (vqrdmulhh_laneq_s16, int16_t, int16_t, int16x8_t, 7)

/*
** test_vqrdmulh_s32:
** sqrdmulh	v0\.2s, v0\.2s, v1\.2s
** ret
*/
TEST_BINARY (vqrdmulh_s32, int32x2_t, int32x2_t, int32x2_t)

/*
** test_vqrdmulhq_s32:
** sqrdmulh	v0\.4s, v0\.4s, v1\.4s
** ret
*/
TEST_BINARY (vqrdmulhq_s32, int32x4_t, int32x4_t, int32x4_t)

/*
** test_vqrdmulh_n_s32:
** fmov	s([0-9]+), w0
** sqrdmulh	v0\.2s, v0\.2s, v\1\.s\[0\]
** ret
*/
TEST_BINARY (vqrdmulh_n_s32, int32x2_t, int32x2_t, int32_t)

/*
** test_vqrdmulhq_n_s32:
** fmov	s([0-9]+), w0
** sqrdmulh	v0\.4s, v0\.4s, v\1\.s\[0\]
** ret
*/
TEST_BINARY (vqrdmulhq_n_s32, int32x4_t, int32x4_t, int32_t)

/*
** test_vqrdmulh_lane_s32_1:
** sqrdmulh	v0\.2s, v0\.2s, v1\.s\[1\]
** ret
*/
TEST_BINARY_N (vqrdmulh_lane_s32, int32x2_t, int32x2_t, int32x2_t, 1)

/*
** test_vqrdmulhq_lane_s32_1:
** sqrdmulh	v0\.4s, v0\.4s, v1\.s\[1\]
** ret
*/
TEST_BINARY_N (vqrdmulhq_lane_s32, int32x4_t, int32x4_t, int32x2_t, 1)

/*
** test_vqrdmulh_laneq_s32_3:
** sqrdmulh	v0\.2s, v0\.2s, v1\.s\[3\]
** ret
*/
TEST_BINARY_N (vqrdmulh_laneq_s32, int32x2_t, int32x2_t, int32x4_t, 3)

/*
** test_vqrdmulhq_laneq_s32_3:
** sqrdmulh	v0\.4s, v0\.4s, v1\.s\[3\]
** ret
*/
TEST_BINARY_N (vqrdmulhq_laneq_s32, int32x4_t, int32x4_t, int32x4_t, 3)

/*
** test_vqrdmulhs_s32:
** fmov	s([0-9]+), w0
** fmov	s([0-9]+), w1
** sqrdmulh	s\1, s\1, s\2
** fmov	w0, s\1
** ret
*/
TEST_BINARY (vqrdmulhs_s32, int32_t, int32_t, int32_t)

/*
** test_vqrdmulhs_lane_s32_1:
** fmov	s([0-9]+), w0
** sqrdmulh	s\1, s\1, v0\.s\[1\]
** fmov	w0, s\1
** ret
*/
TEST_BINARY_N (vqrdmulhs_lane_s32, int32_t, int32_t, int32x2_t, 1)

/*
** test_vqrdmulhs_laneq_s32_3:
** fmov	s([0-9]+), w0
** sqrdmulh	s\1, s\1, v0\.s\[3\]
** fmov	w0, s\1
** ret
*/
TEST_BINARY_N (vqrdmulhs_laneq_s32, int32_t, int32_t, int32x4_t, 3)
