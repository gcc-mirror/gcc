/* { dg-do compile } */
/* { dg-final { check-function-bodies "**" "" } } */

#include "arm_neon_test.h"

/*
** test_vqdmull_s16:
** sqdmull	v0\.4s, v0\.4h, v1\.4h
** ret
*/
TEST_BINARY (vqdmull_s16, int32x4_t, int16x4_t, int16x4_t)

/*
** test_vqdmull_high_s16:
** sqdmull2	v0\.4s, v0\.8h, v1\.8h
** ret
*/
TEST_BINARY (vqdmull_high_s16, int32x4_t, int16x8_t, int16x8_t)

/*
** test_vqdmull_n_s16:
** dup	v([0-9]+)\.4h, w0
** sqdmull	v0\.4s, v0\.4h, v\1\.h\[0\]
** ret
*/
TEST_BINARY (vqdmull_n_s16, int32x4_t, int16x4_t, int16_t)

/*
** test_vqdmull_high_n_s16:
** dup	v([0-9]+)\.4h, w0
** sqdmull2	v0\.4s, v0\.8h, v\1\.h\[0\]
** ret
*/
TEST_BINARY (vqdmull_high_n_s16, int32x4_t, int16x8_t, int16_t)

/*
** test_vqdmull_lane_s16_3:
** sqdmull	v0\.4s, v0\.4h, v1\.h\[3\]
** ret
*/
TEST_BINARY_N (vqdmull_lane_s16, int32x4_t, int16x4_t, int16x4_t, 3)

/*
** test_vqdmull_laneq_s16_7:
** sqdmull	v0\.4s, v0\.4h, v1\.h\[7\]
** ret
*/
TEST_BINARY_N (vqdmull_laneq_s16, int32x4_t, int16x4_t, int16x8_t, 7)

/*
** test_vqdmull_high_lane_s16_3:
** sqdmull2	v0\.4s, v0\.8h, v1\.h\[3\]
** ret
*/
TEST_BINARY_N (vqdmull_high_lane_s16, int32x4_t, int16x8_t, int16x4_t, 3)

/*
** test_vqdmull_high_laneq_s16_7:
** sqdmull2	v0\.4s, v0\.8h, v1\.h\[7\]
** ret
*/
TEST_BINARY_N (vqdmull_high_laneq_s16, int32x4_t, int16x8_t, int16x8_t, 7)

/*
** test_vqdmullh_s16:
** dup	v([0-9]+)\.4h, w0
** dup	v([0-9]+)\.4h, w1
** sqdmull	s\2, h\2, h\1
** fmov	w0, s\2
** ret
*/
TEST_BINARY (vqdmullh_s16, int32_t, int16_t, int16_t)

/*
** test_vqdmullh_lane_s16_3:
** dup	v([0-9]+)\.4h, w0
** sqdmull	s\1, h\1, v0\.h\[3\]
** fmov	w0, s\1
** ret
*/
TEST_BINARY_N (vqdmullh_lane_s16, int32_t, int16_t, int16x4_t, 3)

/*
** test_vqdmullh_laneq_s16_7:
** dup	v([0-9]+)\.4h, w0
** sqdmull	s\1, h\1, v0\.h\[7\]
** fmov	w0, s\1
** ret
*/
TEST_BINARY_N (vqdmullh_laneq_s16, int32_t, int16_t, int16x8_t, 7)

/*
** test_vqdmull_s32:
** sqdmull	v0\.2d, v0\.2s, v1\.2s
** ret
*/
TEST_BINARY (vqdmull_s32, int64x2_t, int32x2_t, int32x2_t)

/*
** test_vqdmull_high_s32:
** sqdmull2	v0\.2d, v0\.4s, v1\.4s
** ret
*/
TEST_BINARY (vqdmull_high_s32, int64x2_t, int32x4_t, int32x4_t)

/*
** test_vqdmull_n_s32:
** fmov	s([0-9]+), w0
** sqdmull	v0\.2d, v0\.2s, v\1\.s\[0\]
** ret
*/
TEST_BINARY (vqdmull_n_s32, int64x2_t, int32x2_t, int32_t)

/*
** test_vqdmull_high_n_s32:
** fmov	s([0-9]+), w0
** sqdmull2	v0\.2d, v0\.4s, v\1\.s\[0\]
** ret
*/
TEST_BINARY (vqdmull_high_n_s32, int64x2_t, int32x4_t, int32_t)

/*
** test_vqdmull_lane_s32_1:
** sqdmull	v0\.2d, v0\.2s, v1\.s\[1\]
** ret
*/
TEST_BINARY_N (vqdmull_lane_s32, int64x2_t, int32x2_t, int32x2_t, 1)

/*
** test_vqdmull_laneq_s32_3:
** sqdmull	v0\.2d, v0\.2s, v1\.s\[3\]
** ret
*/
TEST_BINARY_N (vqdmull_laneq_s32, int64x2_t, int32x2_t, int32x4_t, 3)

/*
** test_vqdmull_high_lane_s32_1:
** sqdmull2	v0\.2d, v0\.4s, v1\.s\[1\]
** ret
*/
TEST_BINARY_N (vqdmull_high_lane_s32, int64x2_t, int32x4_t, int32x2_t, 1)

/*
** test_vqdmull_high_laneq_s32_3:
** sqdmull2	v0\.2d, v0\.4s, v1\.s\[3\]
** ret
*/
TEST_BINARY_N (vqdmull_high_laneq_s32, int64x2_t, int32x4_t, int32x4_t, 3)

/*
** test_vqdmulls_s32:
** fmov	s([0-9]+), w0
** fmov	s([0-9]+), w1
** sqdmull	d\1, s\1, s\2
** fmov	x0, d\1
** ret
*/
TEST_BINARY (vqdmulls_s32, int64_t, int32_t, int32_t)

/*
** test_vqdmulls_lane_s32_1:
** fmov	s([0-9]+), w0
** sqdmull	d\1, s\1, v0\.s\[1\]
** fmov	x0, d\1
** ret
*/
TEST_BINARY_N (vqdmulls_lane_s32, int64_t, int32_t, int32x2_t, 1)

/*
** test_vqdmulls_laneq_s32_3:
** fmov	s([0-9]+), w0
** sqdmull	d\1, s\1, v0\.s\[3\]
** fmov	x0, d\1
** ret
*/
TEST_BINARY_N (vqdmulls_laneq_s32, int64_t, int32_t, int32x4_t, 3)
