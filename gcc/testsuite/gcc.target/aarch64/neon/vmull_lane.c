/* { dg-do compile } */
/* { dg-final { check-function-bodies "**" "" } } */

#include "arm_neon_test.h"

/*
** test_vmull_n_u16:
** dup	v([0-9]+)\.4h, w0
** umull	v0\.4s, v0\.4h, v\1\.h\[0\]
** ret
*/
TEST_BINARY (vmull_n_u16, uint32x4_t, uint16x4_t, uint16_t)

/*
** test_vmull_high_n_u16:
** dup	v([0-9]+)\.4h, w0
** umull2	v0\.4s, v0\.8h, v\1\.h\[0\]
** ret
*/
TEST_BINARY (vmull_high_n_u16, uint32x4_t, uint16x8_t, uint16_t)

/*
** test_vmull_lane_u16_3:
** umull	v0\.4s, v0\.4h, v1\.h\[3\]
** ret
*/
TEST_BINARY_N (vmull_lane_u16, uint32x4_t, uint16x4_t, uint16x4_t, 3)

/*
** test_vmull_laneq_u16_7:
** umull	v0\.4s, v0\.4h, v1\.h\[7\]
** ret
*/
TEST_BINARY_N (vmull_laneq_u16, uint32x4_t, uint16x4_t, uint16x8_t, 7)

/*
** test_vmull_high_lane_u16_3:
** umull2	v0\.4s, v0\.8h, v1\.h\[3\]
** ret
*/
TEST_BINARY_N (vmull_high_lane_u16, uint32x4_t, uint16x8_t, uint16x4_t, 3)

/*
** test_vmull_high_laneq_u16_7:
** umull2	v0\.4s, v0\.8h, v1\.h\[7\]
** ret
*/
TEST_BINARY_N (vmull_high_laneq_u16, uint32x4_t, uint16x8_t, uint16x8_t, 7)

/*
** test_vmull_n_s16:
** dup	v([0-9]+)\.4h, w0
** smull	v0\.4s, v0\.4h, v\1\.h\[0\]
** ret
*/
TEST_BINARY (vmull_n_s16, int32x4_t, int16x4_t, int16_t)

/*
** test_vmull_high_n_s16:
** dup	v([0-9]+)\.4h, w0
** smull2	v0\.4s, v0\.8h, v\1\.h\[0\]
** ret
*/
TEST_BINARY (vmull_high_n_s16, int32x4_t, int16x8_t, int16_t)

/*
** test_vmull_lane_s16_3:
** smull	v0\.4s, v0\.4h, v1\.h\[3\]
** ret
*/
TEST_BINARY_N (vmull_lane_s16, int32x4_t, int16x4_t, int16x4_t, 3)

/*
** test_vmull_laneq_s16_7:
** smull	v0\.4s, v0\.4h, v1\.h\[7\]
** ret
*/
TEST_BINARY_N (vmull_laneq_s16, int32x4_t, int16x4_t, int16x8_t, 7)

/*
** test_vmull_high_lane_s16_3:
** smull2	v0\.4s, v0\.8h, v1\.h\[3\]
** ret
*/
TEST_BINARY_N (vmull_high_lane_s16, int32x4_t, int16x8_t, int16x4_t, 3)

/*
** test_vmull_high_laneq_s16_7:
** smull2	v0\.4s, v0\.8h, v1\.h\[7\]
** ret
*/
TEST_BINARY_N (vmull_high_laneq_s16, int32x4_t, int16x8_t, int16x8_t, 7)

/*
** test_vmull_n_u32:
** fmov	s([0-9]+), w0
** umull	v0\.2d, v0\.2s, v\1\.s\[0\]
** ret
*/
TEST_BINARY (vmull_n_u32, uint64x2_t, uint32x2_t, uint32_t)

/*
** test_vmull_high_n_u32:
** fmov	s([0-9]+), w0
** umull2	v0\.2d, v0\.4s, v\1\.s\[0\]
** ret
*/
TEST_BINARY (vmull_high_n_u32, uint64x2_t, uint32x4_t, uint32_t)

/*
** test_vmull_lane_u32_1:
** umull	v0\.2d, v0\.2s, v1\.s\[1\]
** ret
*/
TEST_BINARY_N (vmull_lane_u32, uint64x2_t, uint32x2_t, uint32x2_t, 1)

/*
** test_vmull_laneq_u32_3:
** umull	v0\.2d, v0\.2s, v1\.s\[3\]
** ret
*/
TEST_BINARY_N (vmull_laneq_u32, uint64x2_t, uint32x2_t, uint32x4_t, 3)

/*
** test_vmull_high_lane_u32_1:
** umull2	v0\.2d, v0\.4s, v1\.s\[1\]
** ret
*/
TEST_BINARY_N (vmull_high_lane_u32, uint64x2_t, uint32x4_t, uint32x2_t, 1)

/*
** test_vmull_high_laneq_u32_3:
** umull2	v0\.2d, v0\.4s, v1\.s\[3\]
** ret
*/
TEST_BINARY_N (vmull_high_laneq_u32, uint64x2_t, uint32x4_t, uint32x4_t, 3)

/*
** test_vmull_n_s32:
** fmov	s([0-9]+), w0
** smull	v0\.2d, v0\.2s, v\1\.s\[0\]
** ret
*/
TEST_BINARY (vmull_n_s32, int64x2_t, int32x2_t, int32_t)

/*
** test_vmull_high_n_s32:
** fmov	s([0-9]+), w0
** smull2	v0\.2d, v0\.4s, v\1\.s\[0\]
** ret
*/
TEST_BINARY (vmull_high_n_s32, int64x2_t, int32x4_t, int32_t)

/*
** test_vmull_lane_s32_1:
** smull	v0\.2d, v0\.2s, v1\.s\[1\]
** ret
*/
TEST_BINARY_N (vmull_lane_s32, int64x2_t, int32x2_t, int32x2_t, 1)

/*
** test_vmull_laneq_s32_3:
** smull	v0\.2d, v0\.2s, v1\.s\[3\]
** ret
*/
TEST_BINARY_N (vmull_laneq_s32, int64x2_t, int32x2_t, int32x4_t, 3)

/*
** test_vmull_high_lane_s32_1:
** smull2	v0\.2d, v0\.4s, v1\.s\[1\]
** ret
*/
TEST_BINARY_N (vmull_high_lane_s32, int64x2_t, int32x4_t, int32x2_t, 1)

/*
** test_vmull_high_laneq_s32_3:
** smull2	v0\.2d, v0\.4s, v1\.s\[3\]
** ret
*/
TEST_BINARY_N (vmull_high_laneq_s32, int64x2_t, int32x4_t, int32x4_t, 3)

/*
** redirect_vmull_lane_s16:
** smull2	v0\.4s, v0\.8h, v1\.h\[3\]
** ret
*/
int32x4_t
redirect_vmull_lane_s16 (int16x8_t a, int16x4_t v)
{
  return vmull_lane_s16 (vget_high_s16 (a), v, 3);
}

/*
** redirect_vmull_laneq_u16:
** umull2	v0\.4s, v0\.8h, v1\.h\[7\]
** ret
*/
uint32x4_t
redirect_vmull_laneq_u16 (uint16x8_t a, uint16x8_t v)
{
  return vmull_laneq_u16 (vget_high_u16 (a), v, 7);
}

/*
** redirect_vmull_n_s32:
** fmov	s([0-9]+), w0
** smull2	v0\.2d, v0\.4s, v\1\.s\[0\]
** ret
*/
int64x2_t
redirect_vmull_n_s32 (int32x4_t a, int32_t b)
{
  return vmull_n_s32 (vget_high_s32 (a), b);
}
