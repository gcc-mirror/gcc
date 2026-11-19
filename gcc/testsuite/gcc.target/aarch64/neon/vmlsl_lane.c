/* { dg-do compile } */
/* { dg-final { check-function-bodies "**" "" } } */

#include "arm_neon_test.h"

/*
** test_vmlsl_n_u16:
** dup	v([0-9]+)\.4h, w0
** umlsl	v0\.4s, v1\.4h, v\1\.h\[0\]
** ret
*/
TEST_TERNARY (vmlsl_n_u16, uint32x4_t, uint32x4_t, uint16x4_t, uint16_t)

/*
** test_vmlsl_high_n_u16:
** dup	v([0-9]+)\.4h, w0
** umlsl2	v0\.4s, v1\.8h, v\1\.h\[0\]
** ret
*/
TEST_TERNARY (vmlsl_high_n_u16, uint32x4_t, uint32x4_t, uint16x8_t, uint16_t)

/*
** test_vmlsl_lane_u16_3:
** umlsl	v0\.4s, v1\.4h, v2\.h\[3\]
** ret
*/
TEST_TERNARY_N (vmlsl_lane_u16, uint32x4_t, uint32x4_t, uint16x4_t, uint16x4_t, 3)

/*
** test_vmlsl_laneq_u16_7:
** umlsl	v0\.4s, v1\.4h, v2\.h\[7\]
** ret
*/
TEST_TERNARY_N (vmlsl_laneq_u16, uint32x4_t, uint32x4_t, uint16x4_t, uint16x8_t, 7)

/*
** test_vmlsl_high_lane_u16_3:
** umlsl2	v0\.4s, v1\.8h, v2\.h\[3\]
** ret
*/
TEST_TERNARY_N (vmlsl_high_lane_u16, uint32x4_t, uint32x4_t, uint16x8_t, uint16x4_t, 3)

/*
** test_vmlsl_high_laneq_u16_7:
** umlsl2	v0\.4s, v1\.8h, v2\.h\[7\]
** ret
*/
TEST_TERNARY_N (vmlsl_high_laneq_u16, uint32x4_t, uint32x4_t, uint16x8_t, uint16x8_t, 7)

/*
** test_vmlsl_n_s16:
** dup	v([0-9]+)\.4h, w0
** smlsl	v0\.4s, v1\.4h, v\1\.h\[0\]
** ret
*/
TEST_TERNARY (vmlsl_n_s16, int32x4_t, int32x4_t, int16x4_t, int16_t)

/*
** test_vmlsl_high_n_s16:
** dup	v([0-9]+)\.4h, w0
** smlsl2	v0\.4s, v1\.8h, v\1\.h\[0\]
** ret
*/
TEST_TERNARY (vmlsl_high_n_s16, int32x4_t, int32x4_t, int16x8_t, int16_t)

/*
** test_vmlsl_lane_s16_3:
** smlsl	v0\.4s, v1\.4h, v2\.h\[3\]
** ret
*/
TEST_TERNARY_N (vmlsl_lane_s16, int32x4_t, int32x4_t, int16x4_t, int16x4_t, 3)

/*
** test_vmlsl_laneq_s16_7:
** smlsl	v0\.4s, v1\.4h, v2\.h\[7\]
** ret
*/
TEST_TERNARY_N (vmlsl_laneq_s16, int32x4_t, int32x4_t, int16x4_t, int16x8_t, 7)

/*
** test_vmlsl_high_lane_s16_3:
** smlsl2	v0\.4s, v1\.8h, v2\.h\[3\]
** ret
*/
TEST_TERNARY_N (vmlsl_high_lane_s16, int32x4_t, int32x4_t, int16x8_t, int16x4_t, 3)

/*
** test_vmlsl_high_laneq_s16_7:
** smlsl2	v0\.4s, v1\.8h, v2\.h\[7\]
** ret
*/
TEST_TERNARY_N (vmlsl_high_laneq_s16, int32x4_t, int32x4_t, int16x8_t, int16x8_t, 7)

/*
** test_vmlsl_n_u32:
** fmov	s([0-9]+), w0
** umlsl	v0\.2d, v1\.2s, v\1\.s\[0\]
** ret
*/
TEST_TERNARY (vmlsl_n_u32, uint64x2_t, uint64x2_t, uint32x2_t, uint32_t)

/*
** test_vmlsl_high_n_u32:
** fmov	s([0-9]+), w0
** umlsl2	v0\.2d, v1\.4s, v\1\.s\[0\]
** ret
*/
TEST_TERNARY (vmlsl_high_n_u32, uint64x2_t, uint64x2_t, uint32x4_t, uint32_t)

/*
** test_vmlsl_lane_u32_1:
** umlsl	v0\.2d, v1\.2s, v2\.s\[1\]
** ret
*/
TEST_TERNARY_N (vmlsl_lane_u32, uint64x2_t, uint64x2_t, uint32x2_t, uint32x2_t, 1)

/*
** test_vmlsl_laneq_u32_3:
** umlsl	v0\.2d, v1\.2s, v2\.s\[3\]
** ret
*/
TEST_TERNARY_N (vmlsl_laneq_u32, uint64x2_t, uint64x2_t, uint32x2_t, uint32x4_t, 3)

/*
** test_vmlsl_high_lane_u32_1:
** umlsl2	v0\.2d, v1\.4s, v2\.s\[1\]
** ret
*/
TEST_TERNARY_N (vmlsl_high_lane_u32, uint64x2_t, uint64x2_t, uint32x4_t, uint32x2_t, 1)

/*
** test_vmlsl_high_laneq_u32_3:
** umlsl2	v0\.2d, v1\.4s, v2\.s\[3\]
** ret
*/
TEST_TERNARY_N (vmlsl_high_laneq_u32, uint64x2_t, uint64x2_t, uint32x4_t, uint32x4_t, 3)

/*
** test_vmlsl_n_s32:
** fmov	s([0-9]+), w0
** smlsl	v0\.2d, v1\.2s, v\1\.s\[0\]
** ret
*/
TEST_TERNARY (vmlsl_n_s32, int64x2_t, int64x2_t, int32x2_t, int32_t)

/*
** test_vmlsl_high_n_s32:
** fmov	s([0-9]+), w0
** smlsl2	v0\.2d, v1\.4s, v\1\.s\[0\]
** ret
*/
TEST_TERNARY (vmlsl_high_n_s32, int64x2_t, int64x2_t, int32x4_t, int32_t)

/*
** test_vmlsl_lane_s32_1:
** smlsl	v0\.2d, v1\.2s, v2\.s\[1\]
** ret
*/
TEST_TERNARY_N (vmlsl_lane_s32, int64x2_t, int64x2_t, int32x2_t, int32x2_t, 1)

/*
** test_vmlsl_laneq_s32_3:
** smlsl	v0\.2d, v1\.2s, v2\.s\[3\]
** ret
*/
TEST_TERNARY_N (vmlsl_laneq_s32, int64x2_t, int64x2_t, int32x2_t, int32x4_t, 3)

/*
** test_vmlsl_high_lane_s32_1:
** smlsl2	v0\.2d, v1\.4s, v2\.s\[1\]
** ret
*/
TEST_TERNARY_N (vmlsl_high_lane_s32, int64x2_t, int64x2_t, int32x4_t, int32x2_t, 1)

/*
** test_vmlsl_high_laneq_s32_3:
** smlsl2	v0\.2d, v1\.4s, v2\.s\[3\]
** ret
*/
TEST_TERNARY_N (vmlsl_high_laneq_s32, int64x2_t, int64x2_t, int32x4_t, int32x4_t, 3)

/*
** redirect_vmlsl_laneq_s16:
** smlsl2	v0\.4s, v1\.8h, v2\.h\[7\]
** ret
*/
int32x4_t
redirect_vmlsl_laneq_s16 (int32x4_t acc, int16x8_t a, int16x8_t v)
{
  return vmlsl_laneq_s16 (acc, vget_high_s16 (a), v, 7);
}

/*
** redirect_vmlsl_n_s32:
** fmov	s([0-9]+), w0
** smlsl2	v0\.2d, v1\.4s, v\1\.s\[0\]
** ret
*/
int64x2_t
redirect_vmlsl_n_s32 (int64x2_t acc, int32x4_t a, int32_t b)
{
  return vmlsl_n_s32 (acc, vget_high_s32 (a), b);
}
