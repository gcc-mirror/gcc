/* { dg-do compile } */
/* { dg-final { check-function-bodies "**" "" } } */

#include "arm_neon_test.h"

/*
** test_vrsqrte_f16:
** frsqrte	v0\.4h, v0\.4h
** ret
*/
TEST_UNIFORM_UNARY (vrsqrte_f16, float16x4_t)

/*
** test_vrsqrteq_f16:
** frsqrte	v0\.8h, v0\.8h
** ret
*/
TEST_UNIFORM_UNARY (vrsqrteq_f16, float16x8_t)

/*
** test_vrsqrte_f32:
** frsqrte	v0\.2s, v0\.2s
** ret
*/
TEST_UNIFORM_UNARY (vrsqrte_f32, float32x2_t)

/*
** test_vrsqrteq_f32:
** frsqrte	v0\.4s, v0\.4s
** ret
*/
TEST_UNIFORM_UNARY (vrsqrteq_f32, float32x4_t)

/*
** test_vrsqrte_f64:
** frsqrte	d0, d0
** ret
*/
TEST_UNIFORM_UNARY (vrsqrte_f64, float64x1_t)

/*
** test_vrsqrteq_f64:
** frsqrte	v0\.2d, v0\.2d
** ret
*/
TEST_UNIFORM_UNARY (vrsqrteq_f64, float64x2_t)

/*
** test_vrsqrtes_f32:
** frsqrte	s0, s0
** ret
*/
TEST_UNIFORM_UNARY (vrsqrtes_f32, float32_t)

/*
** test_vrsqrted_f64:
** frsqrte	d0, d0
** ret
*/
TEST_UNIFORM_UNARY (vrsqrted_f64, float64_t)

/*
** test_vrsqrte_u32:
** ursqrte	v0\.2s, v0\.2s
** ret
*/
TEST_UNIFORM_UNARY (vrsqrte_u32, uint32x2_t)

/*
** test_vrsqrteq_u32:
** ursqrte	v0\.4s, v0\.4s
** ret
*/
TEST_UNIFORM_UNARY (vrsqrteq_u32, uint32x4_t)
