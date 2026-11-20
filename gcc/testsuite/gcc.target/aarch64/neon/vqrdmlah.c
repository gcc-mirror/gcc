/* { dg-do compile } */
/* { dg-final { check-function-bodies "**" "" } } */

#include "arm_neon_test.h"

/*
** test_vqrdmlah_s16:
** sqrdmlah	v0\.4h, v1\.4h, v2\.4h
** ret
*/
TEST_TERNARY (vqrdmlah_s16, int16x4_t, int16x4_t, int16x4_t, int16x4_t)

/*
** test_vqrdmlahq_s16:
** sqrdmlah	v0\.8h, v1\.8h, v2\.8h
** ret
*/
TEST_TERNARY (vqrdmlahq_s16, int16x8_t, int16x8_t, int16x8_t, int16x8_t)

/*
** test_vqrdmlah_lane_s16_3:
** sqrdmlah	v0\.4h, v1\.4h, v2\.h\[3\]
** ret
*/
TEST_TERNARY_N (vqrdmlah_lane_s16, int16x4_t, int16x4_t, int16x4_t, int16x4_t, 3)

/*
** test_vqrdmlahq_lane_s16_3:
** sqrdmlah	v0\.8h, v1\.8h, v2\.h\[3\]
** ret
*/
TEST_TERNARY_N (vqrdmlahq_lane_s16, int16x8_t, int16x8_t, int16x8_t, int16x4_t, 3)

/*
** test_vqrdmlah_laneq_s16_7:
** sqrdmlah	v0\.4h, v1\.4h, v2\.h\[7\]
** ret
*/
TEST_TERNARY_N (vqrdmlah_laneq_s16, int16x4_t, int16x4_t, int16x4_t, int16x8_t, 7)

/*
** test_vqrdmlahq_laneq_s16_7:
** sqrdmlah	v0\.8h, v1\.8h, v2\.h\[7\]
** ret
*/
TEST_TERNARY_N (vqrdmlahq_laneq_s16, int16x8_t, int16x8_t, int16x8_t, int16x8_t, 7)

/*
** test_vqrdmlahh_s16:
** dup	v([0-9]+)\.4h, w0
** dup	v([0-9]+)\.4h, w1
** dup	v([0-9]+)\.4h, w2
** sqrdmlah	h\1, h\2, h\3
** umov	w0, v\1\.h\[0\]
** ret
*/
TEST_TERNARY (vqrdmlahh_s16, int16_t, int16_t, int16_t, int16_t)

/*
** test_vqrdmlahh_lane_s16_3:
** dup	v([0-9]+)\.4h, w0
** dup	v([0-9]+)\.4h, w1
** sqrdmlah	h\1, h\2, v0\.h\[3\]
** umov	w0, v\1\.h\[0\]
** ret
*/
TEST_TERNARY_N (vqrdmlahh_lane_s16, int16_t, int16_t, int16_t, int16x4_t, 3)

/*
** test_vqrdmlahh_laneq_s16_7:
** dup	v([0-9]+)\.4h, w0
** dup	v([0-9]+)\.4h, w1
** sqrdmlah	h\1, h\2, v0\.h\[7\]
** umov	w0, v\1\.h\[0\]
** ret
*/
TEST_TERNARY_N (vqrdmlahh_laneq_s16, int16_t, int16_t, int16_t, int16x8_t, 7)

/*
** test_vqrdmlah_s32:
** sqrdmlah	v0\.2s, v1\.2s, v2\.2s
** ret
*/
TEST_TERNARY (vqrdmlah_s32, int32x2_t, int32x2_t, int32x2_t, int32x2_t)

/*
** test_vqrdmlahq_s32:
** sqrdmlah	v0\.4s, v1\.4s, v2\.4s
** ret
*/
TEST_TERNARY (vqrdmlahq_s32, int32x4_t, int32x4_t, int32x4_t, int32x4_t)

/*
** test_vqrdmlah_lane_s32_1:
** sqrdmlah	v0\.2s, v1\.2s, v2\.s\[1\]
** ret
*/
TEST_TERNARY_N (vqrdmlah_lane_s32, int32x2_t, int32x2_t, int32x2_t, int32x2_t, 1)

/*
** test_vqrdmlahq_lane_s32_1:
** sqrdmlah	v0\.4s, v1\.4s, v2\.s\[1\]
** ret
*/
TEST_TERNARY_N (vqrdmlahq_lane_s32, int32x4_t, int32x4_t, int32x4_t, int32x2_t, 1)

/*
** test_vqrdmlah_laneq_s32_3:
** sqrdmlah	v0\.2s, v1\.2s, v2\.s\[3\]
** ret
*/
TEST_TERNARY_N (vqrdmlah_laneq_s32, int32x2_t, int32x2_t, int32x2_t, int32x4_t, 3)

/*
** test_vqrdmlahq_laneq_s32_3:
** sqrdmlah	v0\.4s, v1\.4s, v2\.s\[3\]
** ret
*/
TEST_TERNARY_N (vqrdmlahq_laneq_s32, int32x4_t, int32x4_t, int32x4_t, int32x4_t, 3)

/*
** test_vqrdmlahs_s32:
** fmov	s([0-9]+), w0
** fmov	s([0-9]+), w1
** fmov	s([0-9]+), w2
** sqrdmlah	s\1, s\2, s\3
** fmov	w0, s\1
** ret
*/
TEST_TERNARY (vqrdmlahs_s32, int32_t, int32_t, int32_t, int32_t)

/*
** test_vqrdmlahs_lane_s32_1:
** fmov	s([0-9]+), w0
** fmov	s([0-9]+), w1
** sqrdmlah	s\1, s\2, v0\.s\[1\]
** fmov	w0, s\1
** ret
*/
TEST_TERNARY_N (vqrdmlahs_lane_s32, int32_t, int32_t, int32_t, int32x2_t, 1)

/*
** test_vqrdmlahs_laneq_s32_3:
** fmov	s([0-9]+), w0
** fmov	s([0-9]+), w1
** sqrdmlah	s\1, s\2, v0\.s\[3\]
** fmov	w0, s\1
** ret
*/
TEST_TERNARY_N (vqrdmlahs_laneq_s32, int32_t, int32_t, int32_t, int32x4_t, 3)
