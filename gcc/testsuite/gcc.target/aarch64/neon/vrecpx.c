/* { dg-do compile } */
/* { dg-final { check-function-bodies "**" "" } } */

#include "arm_neon_test.h"

/*
** test_vrecpxs_f32:
** frecpx	s0, s0
** ret
*/
TEST_UNIFORM_UNARY (vrecpxs_f32, float32_t)

/*
** test_vrecpxd_f64:
** frecpx	d0, d0
** ret
*/
TEST_UNIFORM_UNARY (vrecpxd_f64, float64_t)
