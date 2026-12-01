/* { dg-do compile } */
/* { dg-final { check-function-bodies "**" "" } } */

#include "arm_neon_test.h"

/*
** test_vcvtd_n_s64_f64_16:
**	fcvtzs	x0, d0, #16
**	ret
*/
TEST_UNARY_N (vcvtd_n_s64_f64, int64_t, float64_t, 16)

/*
** test_vcvtd_n_u64_f64_16:
**	fcvtzu	x0, d0, #16
**	ret
*/
TEST_UNARY_N (vcvtd_n_u64_f64, uint64_t, float64_t, 16)

/*
** test_vcvtd_n_f64_s64_16:
**	scvtf	d0, x0, #16
**	ret
*/
TEST_UNARY_N (vcvtd_n_f64_s64, float64_t, int64_t, 16)

/*
** test_vcvtd_n_f64_u64_16:
**	ucvtf	d0, x0, #16
**	ret
*/
TEST_UNARY_N (vcvtd_n_f64_u64, float64_t, uint64_t, 16)
/*
** test_vcvts_n_s32_f32_16:
**	fcvtzs	w0, s0, #16
**	ret
*/
TEST_UNARY_N (vcvts_n_s32_f32, int32_t, float32_t, 16)

/*
** test_vcvts_n_u32_f32_16:
**	fcvtzu	w0, s0, #16
**	ret
*/
TEST_UNARY_N (vcvts_n_u32_f32, uint32_t, float32_t, 16)

/*
** test_vcvts_n_f32_s32_16:
**	scvtf	s0, w0, #16
**	ret
*/
TEST_UNARY_N (vcvts_n_f32_s32, float32_t, int32_t, 16)

/*
** test_vcvts_n_f32_u32_16:
**	ucvtf	s0, w0, #16
**	ret
*/
TEST_UNARY_N (vcvts_n_f32_u32, float32_t, uint32_t, 16)