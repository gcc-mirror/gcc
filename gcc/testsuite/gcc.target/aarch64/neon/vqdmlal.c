/* { dg-do compile } */
/* { dg-final { check-function-bodies "**" "" } } */

#include "arm_neon_test.h"

/*
** test_vqdmlal_s16:
** sqdmlal	v0\.4s, v1\.4h, v2\.4h
** ret
*/
TEST_TERNARY (vqdmlal_s16, int32x4_t, int32x4_t, int16x4_t, int16x4_t)

/*
** test_vqdmlal_high_s16:
** sqdmlal2	v0\.4s, v1\.8h, v2\.8h
** ret
*/
TEST_TERNARY (vqdmlal_high_s16, int32x4_t, int32x4_t, int16x8_t, int16x8_t)

/*
** test_vqdmlal_n_s16:
** dup	v([0-9]+)\.4h, w0
** sqdmlal	v0\.4s, v1\.4h, v\1\.h\[0\]
** ret
*/
TEST_TERNARY (vqdmlal_n_s16, int32x4_t, int32x4_t, int16x4_t, int16_t)

/*
** test_vqdmlal_high_n_s16:
** dup	v([0-9]+)\.4h, w0
** sqdmlal2	v0\.4s, v1\.8h, v\1\.h\[0\]
** ret
*/
TEST_TERNARY (vqdmlal_high_n_s16, int32x4_t, int32x4_t, int16x8_t, int16_t)

/*
** test_vqdmlal_lane_s16_3:
** sqdmlal	v0\.4s, v1\.4h, v2\.h\[3\]
** ret
*/
TEST_TERNARY_N (vqdmlal_lane_s16, int32x4_t, int32x4_t, int16x4_t, int16x4_t, 3)

/*
** test_vqdmlal_laneq_s16_7:
** sqdmlal	v0\.4s, v1\.4h, v2\.h\[7\]
** ret
*/
TEST_TERNARY_N (vqdmlal_laneq_s16, int32x4_t, int32x4_t, int16x4_t, int16x8_t, 7)

/*
** test_vqdmlal_high_lane_s16_3:
** sqdmlal2	v0\.4s, v1\.8h, v2\.h\[3\]
** ret
*/
TEST_TERNARY_N (vqdmlal_high_lane_s16, int32x4_t, int32x4_t, int16x8_t, int16x4_t, 3)

/*
** test_vqdmlal_high_laneq_s16_7:
** sqdmlal2	v0\.4s, v1\.8h, v2\.h\[7\]
** ret
*/
TEST_TERNARY_N (vqdmlal_high_laneq_s16, int32x4_t, int32x4_t, int16x8_t, int16x8_t, 7)

/*
** test_vqdmlalh_s16:
** dup	v([0-9]+)\.4h, w2
** dup	v([0-9]+)\.4h, w1
** fmov	s([0-9]+), w0
** sqdmlal	s\3, h\1, h\2
** fmov	w0, s\3
** ret
*/
TEST_TERNARY (vqdmlalh_s16, int32_t, int32_t, int16_t, int16_t)

/*
** test_vqdmlalh_lane_s16_3:
** dup	v([0-9]+)\.4h, w1
** fmov	s([0-9]+), w0
** sqdmlal	s\2, h\1, v0\.h\[3\]
** fmov	w0, s\2
** ret
*/
TEST_TERNARY_N (vqdmlalh_lane_s16, int32_t, int32_t, int16_t, int16x4_t, 3)

/*
** test_vqdmlalh_laneq_s16_7:
** dup	v([0-9]+)\.4h, w1
** fmov	s([0-9]+), w0
** sqdmlal	s\2, h\1, v0\.h\[7\]
** fmov	w0, s\2
** ret
*/
TEST_TERNARY_N (vqdmlalh_laneq_s16, int32_t, int32_t, int16_t, int16x8_t, 7)

/*
** test_vqdmlal_s32:
** sqdmlal	v0\.2d, v1\.2s, v2\.2s
** ret
*/
TEST_TERNARY (vqdmlal_s32, int64x2_t, int64x2_t, int32x2_t, int32x2_t)

/*
** test_vqdmlal_high_s32:
** sqdmlal2	v0\.2d, v1\.4s, v2\.4s
** ret
*/
TEST_TERNARY (vqdmlal_high_s32, int64x2_t, int64x2_t, int32x4_t, int32x4_t)

/*
** test_vqdmlal_n_s32:
** fmov	s([0-9]+), w0
** sqdmlal	v0\.2d, v1\.2s, v\1\.s\[0\]
** ret
*/
TEST_TERNARY (vqdmlal_n_s32, int64x2_t, int64x2_t, int32x2_t, int32_t)

/*
** test_vqdmlal_high_n_s32:
** fmov	s([0-9]+), w0
** sqdmlal2	v0\.2d, v1\.4s, v\1\.s\[0\]
** ret
*/
TEST_TERNARY (vqdmlal_high_n_s32, int64x2_t, int64x2_t, int32x4_t, int32_t)

/*
** test_vqdmlal_lane_s32_1:
** sqdmlal	v0\.2d, v1\.2s, v2\.s\[1\]
** ret
*/
TEST_TERNARY_N (vqdmlal_lane_s32, int64x2_t, int64x2_t, int32x2_t, int32x2_t, 1)

/*
** test_vqdmlal_laneq_s32_3:
** sqdmlal	v0\.2d, v1\.2s, v2\.s\[3\]
** ret
*/
TEST_TERNARY_N (vqdmlal_laneq_s32, int64x2_t, int64x2_t, int32x2_t, int32x4_t, 3)

/*
** test_vqdmlal_high_lane_s32_1:
** sqdmlal2	v0\.2d, v1\.4s, v2\.s\[1\]
** ret
*/
TEST_TERNARY_N (vqdmlal_high_lane_s32, int64x2_t, int64x2_t, int32x4_t, int32x2_t, 1)

/*
** test_vqdmlal_high_laneq_s32_3:
** sqdmlal2	v0\.2d, v1\.4s, v2\.s\[3\]
** ret
*/
TEST_TERNARY_N (vqdmlal_high_laneq_s32, int64x2_t, int64x2_t, int32x4_t, int32x4_t, 3)

/*
** test_vqdmlals_s32:
** fmov	d([0-9]+), x0
** fmov	s([0-9]+), w1
** fmov	s([0-9]+), w2
** sqdmlal	d\1, s\2, s\3
** fmov	x0, d\1
** ret
*/
TEST_TERNARY (vqdmlals_s32, int64_t, int64_t, int32_t, int32_t)

/*
** test_vqdmlals_lane_s32_1:
** fmov	d([0-9]+), x0
** fmov	s([0-9]+), w1
** sqdmlal	d\1, s\2, v0\.s\[1\]
** fmov	x0, d\1
** ret
*/
TEST_TERNARY_N (vqdmlals_lane_s32, int64_t, int64_t, int32_t, int32x2_t, 1)

/*
** test_vqdmlals_laneq_s32_3:
** fmov	d([0-9]+), x0
** fmov	s([0-9]+), w1
** sqdmlal	d\1, s\2, v0\.s\[3\]
** fmov	x0, d\1
** ret
*/
TEST_TERNARY_N (vqdmlals_laneq_s32, int64_t, int64_t, int32_t, int32x4_t, 3)
