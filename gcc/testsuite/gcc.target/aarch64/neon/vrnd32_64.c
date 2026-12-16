/* { dg-do compile } */
/* { dg-final { check-function-bodies "**" "" } } */

#include "arm_neon_test.h"

/*
** test_vrnd32z_f32:
** frint32z	v0\.2s, v0\.2s
** ret
*/
TEST_UNIFORM_UNARY (vrnd32z_f32, float32x2_t)

/*
** test_vrnd32zq_f32:
** frint32z	v0\.4s, v0\.4s
** ret
*/
TEST_UNIFORM_UNARY (vrnd32zq_f32, float32x4_t)

/*
** test_vrnd32z_f64:
** frint32z	d0, d0
** ret
*/
TEST_UNIFORM_UNARY (vrnd32z_f64, float64x1_t)

/*
** test_vrnd32zq_f64:
** frint32z	v0\.2d, v0\.2d
** ret
*/
TEST_UNIFORM_UNARY (vrnd32zq_f64, float64x2_t)

/*
** test_vrnd32x_f32:
** frint32x	v0\.2s, v0\.2s
** ret
*/
TEST_UNIFORM_UNARY (vrnd32x_f32, float32x2_t)

/*
** test_vrnd32xq_f32:
** frint32x	v0\.4s, v0\.4s
** ret
*/
TEST_UNIFORM_UNARY (vrnd32xq_f32, float32x4_t)

/*
** test_vrnd32x_f64:
** frint32x	d0, d0
** ret
*/
TEST_UNIFORM_UNARY (vrnd32x_f64, float64x1_t)

/*
** test_vrnd32xq_f64:
** frint32x	v0\.2d, v0\.2d
** ret
*/
TEST_UNIFORM_UNARY (vrnd32xq_f64, float64x2_t)

/*
** test_vrnd64z_f32:
** frint64z	v0\.2s, v0\.2s
** ret
*/
TEST_UNIFORM_UNARY (vrnd64z_f32, float32x2_t)

/*
** test_vrnd64zq_f32:
** frint64z	v0\.4s, v0\.4s
** ret
*/
TEST_UNIFORM_UNARY (vrnd64zq_f32, float32x4_t)

/*
** test_vrnd64z_f64:
** frint64z	d0, d0
** ret
*/
TEST_UNIFORM_UNARY (vrnd64z_f64, float64x1_t)

/*
** test_vrnd64zq_f64:
** frint64z	v0\.2d, v0\.2d
** ret
*/
TEST_UNIFORM_UNARY (vrnd64zq_f64, float64x2_t)

/*
** test_vrnd64x_f32:
** frint64x	v0\.2s, v0\.2s
** ret
*/
TEST_UNIFORM_UNARY (vrnd64x_f32, float32x2_t)

/*
** test_vrnd64xq_f32:
** frint64x	v0\.4s, v0\.4s
** ret
*/
TEST_UNIFORM_UNARY (vrnd64xq_f32, float32x4_t)

/*
** test_vrnd64x_f64:
** frint64x	d0, d0
** ret
*/
TEST_UNIFORM_UNARY (vrnd64x_f64, float64x1_t)

/*
** test_vrnd64xq_f64:
** frint64x	v0\.2d, v0\.2d
** ret
*/
TEST_UNIFORM_UNARY (vrnd64xq_f64, float64x2_t)
