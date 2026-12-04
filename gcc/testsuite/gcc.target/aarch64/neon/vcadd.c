/* { dg-do compile } */
/* { dg-final { check-function-bodies "**" "" } } */

#include "arm_neon_test.h"

/*
** test_vcadd_rot90_f16:
** fcadd	v0\.4h, v0\.4h, v1\.4h, #90
** ret
*/
TEST_UNIFORM_BINARY (vcadd_rot90_f16, float16x4_t)

/*
** test_vcaddq_rot90_f16:
** fcadd	v0\.8h, v0\.8h, v1\.8h, #90
** ret
*/
TEST_UNIFORM_BINARY (vcaddq_rot90_f16, float16x8_t)

/*
** test_vcadd_rot90_f32:
** fcadd	v0\.2s, v0\.2s, v1\.2s, #90
** ret
*/
TEST_UNIFORM_BINARY (vcadd_rot90_f32, float32x2_t)

/*
** test_vcaddq_rot90_f32:
** fcadd	v0\.4s, v0\.4s, v1\.4s, #90
** ret
*/
TEST_UNIFORM_BINARY (vcaddq_rot90_f32, float32x4_t)

/*
** test_vcaddq_rot90_f64:
** fcadd	v0\.2d, v0\.2d, v1\.2d, #90
** ret
*/
TEST_UNIFORM_BINARY (vcaddq_rot90_f64, float64x2_t)

/*
** test_vcadd_rot270_f16:
** fcadd	v0\.4h, v0\.4h, v1\.4h, #270
** ret
*/
TEST_UNIFORM_BINARY (vcadd_rot270_f16, float16x4_t)

/*
** test_vcaddq_rot270_f16:
** fcadd	v0\.8h, v0\.8h, v1\.8h, #270
** ret
*/
TEST_UNIFORM_BINARY (vcaddq_rot270_f16, float16x8_t)

/*
** test_vcadd_rot270_f32:
** fcadd	v0\.2s, v0\.2s, v1\.2s, #270
** ret
*/
TEST_UNIFORM_BINARY (vcadd_rot270_f32, float32x2_t)

/*
** test_vcaddq_rot270_f32:
** fcadd	v0\.4s, v0\.4s, v1\.4s, #270
** ret
*/
TEST_UNIFORM_BINARY (vcaddq_rot270_f32, float32x4_t)

/*
** test_vcaddq_rot270_f64:
** fcadd	v0\.2d, v0\.2d, v1\.2d, #270
** ret
*/
TEST_UNIFORM_BINARY (vcaddq_rot270_f64, float64x2_t)
