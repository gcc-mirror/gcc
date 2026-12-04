/* { dg-do compile } */
/* { dg-final { check-function-bodies "**" "" } } */

#include "arm_neon_test.h"

/*
** test_vrsqrts_f16:
** frsqrts	v0\.4h, v0\.4h, v1\.4h
** ret
*/
TEST_UNIFORM_BINARY (vrsqrts_f16, float16x4_t)

/*
** test_vrsqrtsq_f16:
** frsqrts	v0\.8h, v0\.8h, v1\.8h
** ret
*/
TEST_UNIFORM_BINARY (vrsqrtsq_f16, float16x8_t)

/*
** test_vrsqrts_f32:
** frsqrts	v0\.2s, v0\.2s, v1\.2s
** ret
*/
TEST_UNIFORM_BINARY (vrsqrts_f32, float32x2_t)

/*
** test_vrsqrtsq_f32:
** frsqrts	v0\.4s, v0\.4s, v1\.4s
** ret
*/
TEST_UNIFORM_BINARY (vrsqrtsq_f32, float32x4_t)

/*
** test_vrsqrts_f64:
** frsqrts	d0, d0, d1
** ret
*/
TEST_UNIFORM_BINARY (vrsqrts_f64, float64x1_t)

/*
** test_vrsqrtsq_f64:
** frsqrts	v0\.2d, v0\.2d, v1\.2d
** ret
*/
TEST_UNIFORM_BINARY (vrsqrtsq_f64, float64x2_t)

/*
** test_vrsqrtss_f32:
** frsqrts	s0, s0, s1
** ret
*/
TEST_UNIFORM_BINARY (vrsqrtss_f32, float32_t)

/*
** test_vrsqrtsd_f64:
** frsqrts	d0, d0, d1
** ret
*/
TEST_UNIFORM_BINARY (vrsqrtsd_f64, float64_t)
