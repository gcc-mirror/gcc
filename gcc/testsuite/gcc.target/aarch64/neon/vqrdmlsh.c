/* { dg-do compile } */
/* { dg-final { check-function-bodies "**" "" } } */

#include "arm_neon_test.h"

/*
** test_vqrdmlsh_s16:
** sqrdmlsh	v0\.4h, v1\.4h, v2\.4h
** ret
*/
TEST_TERNARY (vqrdmlsh_s16, int16x4_t, int16x4_t, int16x4_t, int16x4_t)

/*
** test_vqrdmlshq_s16:
** sqrdmlsh	v0\.8h, v1\.8h, v2\.8h
** ret
*/
TEST_TERNARY (vqrdmlshq_s16, int16x8_t, int16x8_t, int16x8_t, int16x8_t)

/*
** test_vqrdmlsh_lane_s16_3:
** sqrdmlsh	v0\.4h, v1\.4h, v2\.h\[3\]
** ret
*/
TEST_TERNARY_N (vqrdmlsh_lane_s16, int16x4_t, int16x4_t, int16x4_t, int16x4_t, 3)

/*
** test_vqrdmlshq_lane_s16_3:
** sqrdmlsh	v0\.8h, v1\.8h, v2\.h\[3\]
** ret
*/
TEST_TERNARY_N (vqrdmlshq_lane_s16, int16x8_t, int16x8_t, int16x8_t, int16x4_t, 3)

/*
** test_vqrdmlsh_laneq_s16_7:
** sqrdmlsh	v0\.4h, v1\.4h, v2\.h\[7\]
** ret
*/
TEST_TERNARY_N (vqrdmlsh_laneq_s16, int16x4_t, int16x4_t, int16x4_t, int16x8_t, 7)

/*
** test_vqrdmlshq_laneq_s16_7:
** sqrdmlsh	v0\.8h, v1\.8h, v2\.h\[7\]
** ret
*/
TEST_TERNARY_N (vqrdmlshq_laneq_s16, int16x8_t, int16x8_t, int16x8_t, int16x8_t, 7)

/*
** test_vqrdmlshh_s16:
** dup	v([0-9]+)\.4h, w0
** dup	v([0-9]+)\.4h, w1
** dup	v([0-9]+)\.4h, w2
** sqrdmlsh	h\1, h\2, h\3
** umov	w0, v\1\.h\[0\]
** ret
*/
TEST_TERNARY (vqrdmlshh_s16, int16_t, int16_t, int16_t, int16_t)

/*
** test_vqrdmlshh_lane_s16_3:
** dup	v([0-9]+)\.4h, w0
** dup	v([0-9]+)\.4h, w1
** sqrdmlsh	h\1, h\2, v0\.h\[3\]
** umov	w0, v\1\.h\[0\]
** ret
*/
TEST_TERNARY_N (vqrdmlshh_lane_s16, int16_t, int16_t, int16_t, int16x4_t, 3)

/*
** test_vqrdmlshh_laneq_s16_7:
** dup	v([0-9]+)\.4h, w0
** dup	v([0-9]+)\.4h, w1
** sqrdmlsh	h\1, h\2, v0\.h\[7\]
** umov	w0, v\1\.h\[0\]
** ret
*/
TEST_TERNARY_N (vqrdmlshh_laneq_s16, int16_t, int16_t, int16_t, int16x8_t, 7)

/*
** test_vqrdmlsh_s32:
** sqrdmlsh	v0\.2s, v1\.2s, v2\.2s
** ret
*/
TEST_TERNARY (vqrdmlsh_s32, int32x2_t, int32x2_t, int32x2_t, int32x2_t)

/*
** test_vqrdmlshq_s32:
** sqrdmlsh	v0\.4s, v1\.4s, v2\.4s
** ret
*/
TEST_TERNARY (vqrdmlshq_s32, int32x4_t, int32x4_t, int32x4_t, int32x4_t)

/*
** test_vqrdmlsh_lane_s32_1:
** sqrdmlsh	v0\.2s, v1\.2s, v2\.s\[1\]
** ret
*/
TEST_TERNARY_N (vqrdmlsh_lane_s32, int32x2_t, int32x2_t, int32x2_t, int32x2_t, 1)

/*
** test_vqrdmlshq_lane_s32_1:
** sqrdmlsh	v0\.4s, v1\.4s, v2\.s\[1\]
** ret
*/
TEST_TERNARY_N (vqrdmlshq_lane_s32, int32x4_t, int32x4_t, int32x4_t, int32x2_t, 1)

/*
** test_vqrdmlsh_laneq_s32_3:
** sqrdmlsh	v0\.2s, v1\.2s, v2\.s\[3\]
** ret
*/
TEST_TERNARY_N (vqrdmlsh_laneq_s32, int32x2_t, int32x2_t, int32x2_t, int32x4_t, 3)

/*
** test_vqrdmlshq_laneq_s32_3:
** sqrdmlsh	v0\.4s, v1\.4s, v2\.s\[3\]
** ret
*/
TEST_TERNARY_N (vqrdmlshq_laneq_s32, int32x4_t, int32x4_t, int32x4_t, int32x4_t, 3)

/*
** test_vqrdmlshs_s32:
** fmov	s([0-9]+), w0
** fmov	s([0-9]+), w1
** fmov	s([0-9]+), w2
** sqrdmlsh	s\1, s\2, s\3
** fmov	w0, s\1
** ret
*/
TEST_TERNARY (vqrdmlshs_s32, int32_t, int32_t, int32_t, int32_t)

/*
** test_vqrdmlshs_lane_s32_1:
** fmov	s([0-9]+), w0
** fmov	s([0-9]+), w1
** sqrdmlsh	s\1, s\2, v0\.s\[1\]
** fmov	w0, s\1
** ret
*/
TEST_TERNARY_N (vqrdmlshs_lane_s32, int32_t, int32_t, int32_t, int32x2_t, 1)

/*
** test_vqrdmlshs_laneq_s32_3:
** fmov	s([0-9]+), w0
** fmov	s([0-9]+), w1
** sqrdmlsh	s\1, s\2, v0\.s\[3\]
** fmov	w0, s\1
** ret
*/
TEST_TERNARY_N (vqrdmlshs_laneq_s32, int32_t, int32_t, int32_t, int32x4_t, 3)
