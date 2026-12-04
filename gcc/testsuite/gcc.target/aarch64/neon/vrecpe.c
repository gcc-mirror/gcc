/* { dg-do compile } */
/* { dg-final { check-function-bodies "**" "" } } */

#include "arm_neon_test.h"

/*
** test_vrecpe_f16:
** frecpe	v0\.4h, v0\.4h
** ret
*/
TEST_UNIFORM_UNARY (vrecpe_f16, float16x4_t)

/*
** test_vrecpeq_f16:
** frecpe	v0\.8h, v0\.8h
** ret
*/
TEST_UNIFORM_UNARY (vrecpeq_f16, float16x8_t)

/*
** test_vrecpe_f32:
** frecpe	v0\.2s, v0\.2s
** ret
*/
TEST_UNIFORM_UNARY (vrecpe_f32, float32x2_t)

/*
** test_vrecpeq_f32:
** frecpe	v0\.4s, v0\.4s
** ret
*/
TEST_UNIFORM_UNARY (vrecpeq_f32, float32x4_t)

/*
** test_vrecpe_f64:
** frecpe	d0, d0
** ret
*/
TEST_UNIFORM_UNARY (vrecpe_f64, float64x1_t)

/*
** test_vrecpeq_f64:
** frecpe	v0\.2d, v0\.2d
** ret
*/
TEST_UNIFORM_UNARY (vrecpeq_f64, float64x2_t)

/*
** test_vrecpes_f32:
** frecpe	s0, s0
** ret
*/
TEST_UNIFORM_UNARY (vrecpes_f32, float32_t)

/*
** test_vrecped_f64:
** frecpe	d0, d0
** ret
*/
TEST_UNIFORM_UNARY (vrecped_f64, float64_t)

/*
** test_vrecpe_u32:
** urecpe	v0\.2s, v0\.2s
** ret
*/
TEST_UNIFORM_UNARY (vrecpe_u32, uint32x2_t)

/*
** test_vrecpeq_u32:
** urecpe	v0\.4s, v0\.4s
** ret
*/
TEST_UNIFORM_UNARY (vrecpeq_u32, uint32x4_t)
