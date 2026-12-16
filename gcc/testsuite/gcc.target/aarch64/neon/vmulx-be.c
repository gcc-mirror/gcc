/* { dg-do compile } */
/* { dg-require-effective-target aarch64_mbig_endian } */
/* Avoid a dependence on big-endian C library headers.  */
/* { dg-options "-O2 -mbig-endian -ffreestanding" } */
/* { dg-final { check-function-bodies "**" "" } } */

#include "arm_neon_test.h"

/* The lane index selects the same element on both endiannesses, so these
   are the instructions that the little-endian test expects too.  */

/*
** test_vmulx_lane_f32_1:
** fmulx	v0\.2s, v0\.2s, v1\.s\[1\]
** ret
*/
TEST_BINARY_N (vmulx_lane_f32, float32x2_t, float32x2_t, float32x2_t, 1)

/*
** test_vmulxq_lane_f32_1:
** fmulx	v0\.4s, v0\.4s, v1\.s\[1\]
** ret
*/
TEST_BINARY_N (vmulxq_lane_f32, float32x4_t, float32x4_t, float32x2_t, 1)

/*
** test_vmulx_laneq_f32_3:
** fmulx	v0\.2s, v0\.2s, v1\.s\[3\]
** ret
*/
TEST_BINARY_N (vmulx_laneq_f32, float32x2_t, float32x2_t, float32x4_t, 3)

/*
** test_vmulxs_lane_f32_1:
** fmulx	s0, s0, v1\.s\[1\]
** ret
*/
TEST_BINARY_N (vmulxs_lane_f32, float32_t, float32_t, float32x2_t, 1)

/*
** test_vmulxd_laneq_f64_1:
** fmulx	d0, d0, v1\.d\[1\]
** ret
*/
TEST_BINARY_N (vmulxd_laneq_f64, float64_t, float64_t, float64x2_t, 1)

/*
** test_vmulx_laneq_f16_7:
** dup	v1\.4h, v1\.h\[7\]
** fmulx	v0\.4h, v0\.4h, v1\.4h
** ret
*/
TEST_BINARY_N (vmulx_laneq_f16, float16x4_t, float16x4_t, float16x8_t, 7)

/*
** test_vmulxh_lane_f16_3:
** dup	h1, v1\.h\[3\]
** fmulx	h0, h0, h1
** ret
*/
TEST_BINARY_N (vmulxh_lane_f16, float16_t, float16_t, float16x4_t, 3)

/*
** test_vmulxq_n_f16:
** fmulx	v0\.8h, v0\.8h, v1\.h\[0\]
** ret
*/
TEST_BINARY (vmulxq_n_f16, float16x8_t, float16x8_t, float16_t)
