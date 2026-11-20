/* { dg-do compile } */
/* { dg-final { check-function-bodies "**" "" } } */

#include "arm_neon_test.h"

/*
** test_vqdmulh_s16:
** sqdmulh	v0\.4h, v0\.4h, v1\.4h
** ret
*/
TEST_BINARY (vqdmulh_s16, int16x4_t, int16x4_t, int16x4_t)

/*
** test_vqdmulhq_s16:
** sqdmulh	v0\.8h, v0\.8h, v1\.8h
** ret
*/
TEST_BINARY (vqdmulhq_s16, int16x8_t, int16x8_t, int16x8_t)

/*
** test_vqdmulh_n_s16:
** dup	v([0-9]+)\.4h, w0
** sqdmulh	v0\.4h, v0\.4h, v\1\.h\[0\]
** ret
*/
TEST_BINARY (vqdmulh_n_s16, int16x4_t, int16x4_t, int16_t)

/*
** test_vqdmulhq_n_s16:
** dup	v([0-9]+)\.4h, w0
** sqdmulh	v0\.8h, v0\.8h, v\1\.h\[0\]
** ret
*/
TEST_BINARY (vqdmulhq_n_s16, int16x8_t, int16x8_t, int16_t)

/*
** test_vqdmulh_lane_s16_3:
** sqdmulh	v0\.4h, v0\.4h, v1\.h\[3\]
** ret
*/
TEST_BINARY_N (vqdmulh_lane_s16, int16x4_t, int16x4_t, int16x4_t, 3)

/*
** test_vqdmulhq_lane_s16_3:
** sqdmulh	v0\.8h, v0\.8h, v1\.h\[3\]
** ret
*/
TEST_BINARY_N (vqdmulhq_lane_s16, int16x8_t, int16x8_t, int16x4_t, 3)

/*
** test_vqdmulh_laneq_s16_7:
** sqdmulh	v0\.4h, v0\.4h, v1\.h\[7\]
** ret
*/
TEST_BINARY_N (vqdmulh_laneq_s16, int16x4_t, int16x4_t, int16x8_t, 7)

/*
** test_vqdmulhq_laneq_s16_7:
** sqdmulh	v0\.8h, v0\.8h, v1\.h\[7\]
** ret
*/
TEST_BINARY_N (vqdmulhq_laneq_s16, int16x8_t, int16x8_t, int16x8_t, 7)

/*
** test_vqdmulhh_s16:
** dup	v([0-9]+)\.4h, w0
** dup	v([0-9]+)\.4h, w1
** sqdmulh	h\1, h\1, h\2
** umov	w0, v\1\.h\[0\]
** ret
*/
TEST_BINARY (vqdmulhh_s16, int16_t, int16_t, int16_t)

/*
** test_vqdmulhh_lane_s16_3:
** dup	v([0-9]+)\.4h, w0
** sqdmulh	h\1, h\1, v0\.h\[3\]
** umov	w0, v\1\.h\[0\]
** ret
*/
TEST_BINARY_N (vqdmulhh_lane_s16, int16_t, int16_t, int16x4_t, 3)

/*
** test_vqdmulhh_laneq_s16_7:
** dup	v([0-9]+)\.4h, w0
** sqdmulh	h\1, h\1, v0\.h\[7\]
** umov	w0, v\1\.h\[0\]
** ret
*/
TEST_BINARY_N (vqdmulhh_laneq_s16, int16_t, int16_t, int16x8_t, 7)

/*
** test_vqdmulh_s32:
** sqdmulh	v0\.2s, v0\.2s, v1\.2s
** ret
*/
TEST_BINARY (vqdmulh_s32, int32x2_t, int32x2_t, int32x2_t)

/*
** test_vqdmulhq_s32:
** sqdmulh	v0\.4s, v0\.4s, v1\.4s
** ret
*/
TEST_BINARY (vqdmulhq_s32, int32x4_t, int32x4_t, int32x4_t)

/*
** test_vqdmulh_n_s32:
** fmov	s([0-9]+), w0
** sqdmulh	v0\.2s, v0\.2s, v\1\.s\[0\]
** ret
*/
TEST_BINARY (vqdmulh_n_s32, int32x2_t, int32x2_t, int32_t)

/*
** test_vqdmulhq_n_s32:
** fmov	s([0-9]+), w0
** sqdmulh	v0\.4s, v0\.4s, v\1\.s\[0\]
** ret
*/
TEST_BINARY (vqdmulhq_n_s32, int32x4_t, int32x4_t, int32_t)

/*
** test_vqdmulh_lane_s32_1:
** sqdmulh	v0\.2s, v0\.2s, v1\.s\[1\]
** ret
*/
TEST_BINARY_N (vqdmulh_lane_s32, int32x2_t, int32x2_t, int32x2_t, 1)

/*
** test_vqdmulhq_lane_s32_1:
** sqdmulh	v0\.4s, v0\.4s, v1\.s\[1\]
** ret
*/
TEST_BINARY_N (vqdmulhq_lane_s32, int32x4_t, int32x4_t, int32x2_t, 1)

/*
** test_vqdmulh_laneq_s32_3:
** sqdmulh	v0\.2s, v0\.2s, v1\.s\[3\]
** ret
*/
TEST_BINARY_N (vqdmulh_laneq_s32, int32x2_t, int32x2_t, int32x4_t, 3)

/*
** test_vqdmulhq_laneq_s32_3:
** sqdmulh	v0\.4s, v0\.4s, v1\.s\[3\]
** ret
*/
TEST_BINARY_N (vqdmulhq_laneq_s32, int32x4_t, int32x4_t, int32x4_t, 3)

/*
** test_vqdmulhs_s32:
** fmov	s([0-9]+), w0
** fmov	s([0-9]+), w1
** sqdmulh	s\1, s\1, s\2
** fmov	w0, s\1
** ret
*/
TEST_BINARY (vqdmulhs_s32, int32_t, int32_t, int32_t)

/*
** test_vqdmulhs_lane_s32_1:
** fmov	s([0-9]+), w0
** sqdmulh	s\1, s\1, v0\.s\[1\]
** fmov	w0, s\1
** ret
*/
TEST_BINARY_N (vqdmulhs_lane_s32, int32_t, int32_t, int32x2_t, 1)

/*
** test_vqdmulhs_laneq_s32_3:
** fmov	s([0-9]+), w0
** sqdmulh	s\1, s\1, v0\.s\[3\]
** fmov	w0, s\1
** ret
*/
TEST_BINARY_N (vqdmulhs_laneq_s32, int32_t, int32_t, int32x4_t, 3)
