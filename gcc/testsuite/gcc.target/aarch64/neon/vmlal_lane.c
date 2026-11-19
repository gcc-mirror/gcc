/* { dg-do compile } */
/* { dg-final { check-function-bodies "**" "" } } */

#include "arm_neon_test.h"

/*
** test_vmlal_n_u16:
** dup	v([0-9]+)\.4h, w0
** umlal	v0\.4s, v1\.4h, v\1\.h\[0\]
** ret
*/
TEST_TERNARY (vmlal_n_u16, uint32x4_t, uint32x4_t, uint16x4_t, uint16_t)

/*
** test_vmlal_high_n_u16:
** dup	v([0-9]+)\.4h, w0
** umlal2	v0\.4s, v1\.8h, v\1\.h\[0\]
** ret
*/
TEST_TERNARY (vmlal_high_n_u16, uint32x4_t, uint32x4_t, uint16x8_t, uint16_t)

/*
** test_vmlal_lane_u16_3:
** umlal	v0\.4s, v1\.4h, v2\.h\[3\]
** ret
*/
TEST_TERNARY_N (vmlal_lane_u16, uint32x4_t, uint32x4_t, uint16x4_t, uint16x4_t, 3)

/*
** test_vmlal_laneq_u16_7:
** umlal	v0\.4s, v1\.4h, v2\.h\[7\]
** ret
*/
TEST_TERNARY_N (vmlal_laneq_u16, uint32x4_t, uint32x4_t, uint16x4_t, uint16x8_t, 7)

/*
** test_vmlal_high_lane_u16_3:
** umlal2	v0\.4s, v1\.8h, v2\.h\[3\]
** ret
*/
TEST_TERNARY_N (vmlal_high_lane_u16, uint32x4_t, uint32x4_t, uint16x8_t, uint16x4_t, 3)

/*
** test_vmlal_high_laneq_u16_7:
** umlal2	v0\.4s, v1\.8h, v2\.h\[7\]
** ret
*/
TEST_TERNARY_N (vmlal_high_laneq_u16, uint32x4_t, uint32x4_t, uint16x8_t, uint16x8_t, 7)

/*
** test_vmlal_n_s16:
** dup	v([0-9]+)\.4h, w0
** smlal	v0\.4s, v1\.4h, v\1\.h\[0\]
** ret
*/
TEST_TERNARY (vmlal_n_s16, int32x4_t, int32x4_t, int16x4_t, int16_t)

/*
** test_vmlal_high_n_s16:
** dup	v([0-9]+)\.4h, w0
** smlal2	v0\.4s, v1\.8h, v\1\.h\[0\]
** ret
*/
TEST_TERNARY (vmlal_high_n_s16, int32x4_t, int32x4_t, int16x8_t, int16_t)

/*
** test_vmlal_lane_s16_3:
** smlal	v0\.4s, v1\.4h, v2\.h\[3\]
** ret
*/
TEST_TERNARY_N (vmlal_lane_s16, int32x4_t, int32x4_t, int16x4_t, int16x4_t, 3)

/*
** test_vmlal_laneq_s16_7:
** smlal	v0\.4s, v1\.4h, v2\.h\[7\]
** ret
*/
TEST_TERNARY_N (vmlal_laneq_s16, int32x4_t, int32x4_t, int16x4_t, int16x8_t, 7)

/*
** test_vmlal_high_lane_s16_3:
** smlal2	v0\.4s, v1\.8h, v2\.h\[3\]
** ret
*/
TEST_TERNARY_N (vmlal_high_lane_s16, int32x4_t, int32x4_t, int16x8_t, int16x4_t, 3)

/*
** test_vmlal_high_laneq_s16_7:
** smlal2	v0\.4s, v1\.8h, v2\.h\[7\]
** ret
*/
TEST_TERNARY_N (vmlal_high_laneq_s16, int32x4_t, int32x4_t, int16x8_t, int16x8_t, 7)

/*
** test_vmlal_n_u32:
** fmov	s([0-9]+), w0
** umlal	v0\.2d, v1\.2s, v\1\.s\[0\]
** ret
*/
TEST_TERNARY (vmlal_n_u32, uint64x2_t, uint64x2_t, uint32x2_t, uint32_t)

/*
** test_vmlal_high_n_u32:
** fmov	s([0-9]+), w0
** umlal2	v0\.2d, v1\.4s, v\1\.s\[0\]
** ret
*/
TEST_TERNARY (vmlal_high_n_u32, uint64x2_t, uint64x2_t, uint32x4_t, uint32_t)

/*
** test_vmlal_lane_u32_1:
** umlal	v0\.2d, v1\.2s, v2\.s\[1\]
** ret
*/
TEST_TERNARY_N (vmlal_lane_u32, uint64x2_t, uint64x2_t, uint32x2_t, uint32x2_t, 1)

/*
** test_vmlal_laneq_u32_3:
** umlal	v0\.2d, v1\.2s, v2\.s\[3\]
** ret
*/
TEST_TERNARY_N (vmlal_laneq_u32, uint64x2_t, uint64x2_t, uint32x2_t, uint32x4_t, 3)

/*
** test_vmlal_high_lane_u32_1:
** umlal2	v0\.2d, v1\.4s, v2\.s\[1\]
** ret
*/
TEST_TERNARY_N (vmlal_high_lane_u32, uint64x2_t, uint64x2_t, uint32x4_t, uint32x2_t, 1)

/*
** test_vmlal_high_laneq_u32_3:
** umlal2	v0\.2d, v1\.4s, v2\.s\[3\]
** ret
*/
TEST_TERNARY_N (vmlal_high_laneq_u32, uint64x2_t, uint64x2_t, uint32x4_t, uint32x4_t, 3)

/*
** test_vmlal_n_s32:
** fmov	s([0-9]+), w0
** smlal	v0\.2d, v1\.2s, v\1\.s\[0\]
** ret
*/
TEST_TERNARY (vmlal_n_s32, int64x2_t, int64x2_t, int32x2_t, int32_t)

/*
** test_vmlal_high_n_s32:
** fmov	s([0-9]+), w0
** smlal2	v0\.2d, v1\.4s, v\1\.s\[0\]
** ret
*/
TEST_TERNARY (vmlal_high_n_s32, int64x2_t, int64x2_t, int32x4_t, int32_t)

/*
** test_vmlal_lane_s32_1:
** smlal	v0\.2d, v1\.2s, v2\.s\[1\]
** ret
*/
TEST_TERNARY_N (vmlal_lane_s32, int64x2_t, int64x2_t, int32x2_t, int32x2_t, 1)

/*
** test_vmlal_laneq_s32_3:
** smlal	v0\.2d, v1\.2s, v2\.s\[3\]
** ret
*/
TEST_TERNARY_N (vmlal_laneq_s32, int64x2_t, int64x2_t, int32x2_t, int32x4_t, 3)

/*
** test_vmlal_high_lane_s32_1:
** smlal2	v0\.2d, v1\.4s, v2\.s\[1\]
** ret
*/
TEST_TERNARY_N (vmlal_high_lane_s32, int64x2_t, int64x2_t, int32x4_t, int32x2_t, 1)

/*
** test_vmlal_high_laneq_s32_3:
** smlal2	v0\.2d, v1\.4s, v2\.s\[3\]
** ret
*/
TEST_TERNARY_N (vmlal_high_laneq_s32, int64x2_t, int64x2_t, int32x4_t, int32x4_t, 3)

/*
** redirect_vmlal_lane_s16:
** smlal2	v0\.4s, v1\.8h, v2\.h\[3\]
** ret
*/
int32x4_t
redirect_vmlal_lane_s16 (int32x4_t acc, int16x8_t a, int16x4_t v)
{
  return vmlal_lane_s16 (acc, vget_high_s16 (a), v, 3);
}

/*
** redirect_vmlal_n_u32:
** fmov	s([0-9]+), w0
** umlal2	v0\.2d, v1\.4s, v\1\.s\[0\]
** ret
*/
uint64x2_t
redirect_vmlal_n_u32 (uint64x2_t acc, uint32x4_t a, uint32_t b)
{
  return vmlal_n_u32 (acc, vget_high_u32 (a), b);
}
