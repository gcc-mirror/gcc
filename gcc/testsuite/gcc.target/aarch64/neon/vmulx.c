/* { dg-do compile } */
/* { dg-final { check-function-bodies "**" "" } } */

#include "arm_neon_test.h"

/*
** test_vmulx_f32:
** fmulx	v0\.2s, v0\.2s, v1\.2s
** ret
*/
TEST_BINARY (vmulx_f32, float32x2_t, float32x2_t, float32x2_t)

/*
** test_vmulxq_f32:
** fmulx	v0\.4s, v0\.4s, v1\.4s
** ret
*/
TEST_BINARY (vmulxq_f32, float32x4_t, float32x4_t, float32x4_t)

/*
** test_vmulx_f64:
** fmulx	d0, d0, d1
** ret
*/
TEST_BINARY (vmulx_f64, float64x1_t, float64x1_t, float64x1_t)

/*
** test_vmulxq_f64:
** fmulx	v0\.2d, v0\.2d, v1\.2d
** ret
*/
TEST_BINARY (vmulxq_f64, float64x2_t, float64x2_t, float64x2_t)

/*
** test_vmulxs_f32:
** fmulx	s0, s0, s1
** ret
*/
TEST_BINARY (vmulxs_f32, float32_t, float32_t, float32_t)

/*
** test_vmulxd_f64:
** fmulx	d0, d0, d1
** ret
*/
TEST_BINARY (vmulxd_f64, float64_t, float64_t, float64_t)

/*
** test_vmulx_f16:
** fmulx	v0\.4h, v0\.4h, v1\.4h
** ret
*/
TEST_BINARY (vmulx_f16, float16x4_t, float16x4_t, float16x4_t)

/*
** test_vmulxq_f16:
** fmulx	v0\.8h, v0\.8h, v1\.8h
** ret
*/
TEST_BINARY (vmulxq_f16, float16x8_t, float16x8_t, float16x8_t)

/*
** test_vmulx_lane_f32_1:
** fmulx	v0\.2s, v0\.2s, v1\.s\[1\]
** ret
*/
TEST_BINARY_N (vmulx_lane_f32, float32x2_t, float32x2_t, float32x2_t, 1)

/*
** test_vmulx_lane_f64_0:
** fmulx	d0, d0, d1
** ret
*/
TEST_BINARY_N (vmulx_lane_f64, float64x1_t, float64x1_t, float64x1_t, 0)

/*
** test_vmulxq_lane_f32_1:
** fmulx	v0\.4s, v0\.4s, v1\.s\[1\]
** ret
*/
TEST_BINARY_N (vmulxq_lane_f32, float32x4_t, float32x4_t, float32x2_t, 1)

/*
** test_vmulxq_lane_f64_0:
** fmulx	v0\.2d, v0\.2d, v1\.d\[0\]
** ret
*/
TEST_BINARY_N (vmulxq_lane_f64, float64x2_t, float64x2_t, float64x1_t, 0)

/*
** test_vmulx_laneq_f32_3:
** fmulx	v0\.2s, v0\.2s, v1\.s\[3\]
** ret
*/
TEST_BINARY_N (vmulx_laneq_f32, float32x2_t, float32x2_t, float32x4_t, 3)

/*
** test_vmulx_laneq_f64_1:
** fmulx	d0, d0, v1\.d\[1\]
** ret
*/
TEST_BINARY_N (vmulx_laneq_f64, float64x1_t, float64x1_t, float64x2_t, 1)

/*
** test_vmulxq_laneq_f32_3:
** fmulx	v0\.4s, v0\.4s, v1\.s\[3\]
** ret
*/
TEST_BINARY_N (vmulxq_laneq_f32, float32x4_t, float32x4_t, float32x4_t, 3)

/*
** test_vmulxq_laneq_f64_1:
** fmulx	v0\.2d, v0\.2d, v1\.d\[1\]
** ret
*/
TEST_BINARY_N (vmulxq_laneq_f64, float64x2_t, float64x2_t, float64x2_t, 1)

/*
** test_vmulxs_lane_f32_1:
** fmulx	s0, s0, v1\.s\[1\]
** ret
*/
TEST_BINARY_N (vmulxs_lane_f32, float32_t, float32_t, float32x2_t, 1)

/*
** test_vmulxs_laneq_f32_3:
** fmulx	s0, s0, v1\.s\[3\]
** ret
*/
TEST_BINARY_N (vmulxs_laneq_f32, float32_t, float32_t, float32x4_t, 3)

/*
** test_vmulxd_lane_f64_0:
** fmulx	d0, d0, d1
** ret
*/
TEST_BINARY_N (vmulxd_lane_f64, float64_t, float64_t, float64x1_t, 0)

/*
** test_vmulxd_laneq_f64_1:
** fmulx	d0, d0, v1\.d\[1\]
** ret
*/
TEST_BINARY_N (vmulxd_laneq_f64, float64_t, float64_t, float64x2_t, 1)

/*
** test_vmulxh_lane_f16_3:
** dup	h1, v1\.h\[3\]
** fmulx	h0, h0, h1
** ret
*/
TEST_BINARY_N (vmulxh_lane_f16, float16_t, float16_t, float16x4_t, 3)

/*
** test_vmulxh_laneq_f16_7:
** dup	h1, v1\.h\[7\]
** fmulx	h0, h0, h1
** ret
*/
TEST_BINARY_N (vmulxh_laneq_f16, float16_t, float16_t, float16x8_t, 7)

/*
** test_vmulx_lane_f16_3:
** dup	v1\.4h, v1\.h\[3\]
** fmulx	v0\.4h, v0\.4h, v1\.4h
** ret
*/
TEST_BINARY_N (vmulx_lane_f16, float16x4_t, float16x4_t, float16x4_t, 3)

/*
** test_vmulxq_lane_f16_3:
** dup	v1\.8h, v1\.h\[3\]
** fmulx	v0\.8h, v0\.8h, v1\.8h
** ret
*/
TEST_BINARY_N (vmulxq_lane_f16, float16x8_t, float16x8_t, float16x4_t, 3)

/*
** test_vmulx_laneq_f16_7:
** dup	v1\.4h, v1\.h\[7\]
** fmulx	v0\.4h, v0\.4h, v1\.4h
** ret
*/
TEST_BINARY_N (vmulx_laneq_f16, float16x4_t, float16x4_t, float16x8_t, 7)

/*
** test_vmulxq_laneq_f16_7:
** dup	v1\.8h, v1\.h\[7\]
** fmulx	v0\.8h, v0\.8h, v1\.8h
** ret
*/
TEST_BINARY_N (vmulxq_laneq_f16, float16x8_t, float16x8_t, float16x8_t, 7)

/*
** test_vmulx_n_f16:
** fmulx	v0\.4h, v0\.4h, v1\.h\[0\]
** ret
*/
TEST_BINARY (vmulx_n_f16, float16x4_t, float16x4_t, float16_t)

/*
** test_vmulxq_n_f16:
** fmulx	v0\.8h, v0\.8h, v1\.h\[0\]
** ret
*/
TEST_BINARY (vmulxq_n_f16, float16x8_t, float16x8_t, float16_t)
