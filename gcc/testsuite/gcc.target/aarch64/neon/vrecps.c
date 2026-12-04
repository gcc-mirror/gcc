/* { dg-do compile } */
/* { dg-final { check-function-bodies "**" "" } } */

#include "arm_neon_test.h"

/*
** test_vrecps_f16:
** frecps	v0\.4h, v0\.4h, v1\.4h
** ret
*/
TEST_UNIFORM_BINARY (vrecps_f16, float16x4_t)

/*
** test_vrecpsq_f16:
** frecps	v0\.8h, v0\.8h, v1\.8h
** ret
*/
TEST_UNIFORM_BINARY (vrecpsq_f16, float16x8_t)

/*
** test_vrecps_f32:
** frecps	v0\.2s, v0\.2s, v1\.2s
** ret
*/
TEST_UNIFORM_BINARY (vrecps_f32, float32x2_t)

/*
** test_vrecpsq_f32:
** frecps	v0\.4s, v0\.4s, v1\.4s
** ret
*/
TEST_UNIFORM_BINARY (vrecpsq_f32, float32x4_t)

/*
** test_vrecps_f64:
** frecps	d0, d0, d1
** ret
*/
TEST_UNIFORM_BINARY (vrecps_f64, float64x1_t)

/*
** test_vrecpsq_f64:
** frecps	v0\.2d, v0\.2d, v1\.2d
** ret
*/
TEST_UNIFORM_BINARY (vrecpsq_f64, float64x2_t)

/*
** test_vrecpss_f32:
** frecps	s0, s0, s1
** ret
*/
TEST_UNIFORM_BINARY (vrecpss_f32, float32_t)

/*
** test_vrecpsd_f64:
** frecps	d0, d0, d1
** ret
*/
TEST_UNIFORM_BINARY (vrecpsd_f64, float64_t)
