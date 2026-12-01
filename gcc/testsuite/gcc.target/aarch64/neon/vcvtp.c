/* { dg-do compile } */
/* { dg-final { check-function-bodies "**" "" } } */

#include "arm_neon_test.h"

/*
** test_vcvtp_s32_f32:
**	fcvtps	v0.2s, v0.2s
**	ret
*/
TEST_UNARY (vcvtp_s32_f32, int32x2_t, float32x2_t)

/*
** test_vcvtp_u32_f32:
**	fcvtpu	v0.2s, v0.2s
**	ret
*/
TEST_UNARY (vcvtp_u32_f32, uint32x2_t, float32x2_t)

/*
** test_vcvtp_s64_f64:
**	fcvtps	x0, d0
**	fmov	d0, x0
**	ret
*/
TEST_UNARY (vcvtp_s64_f64, int64x1_t, float64x1_t)

/*
** test_vcvtp_u64_f64:
**	fcvtpu	x0, d0
**	fmov	d0, x0
**	ret
*/
TEST_UNARY (vcvtp_u64_f64, uint64x1_t, float64x1_t)

/*
** test_vcvtp_u16_f16:
**	fcvtpu	v0.4h, v0.4h
**	ret
*/
TEST_UNARY (vcvtp_u16_f16, uint16x4_t, float16x4_t)

/*
** test_vcvtp_s16_f16:
**	fcvtps	v0.4h, v0.4h
**	ret
*/
TEST_UNARY (vcvtp_s16_f16, int16x4_t, float16x4_t)

/*
** test_vcvtpq_s32_f32:
**	fcvtps	v0.4s, v0.4s
**	ret
*/
TEST_UNARY (vcvtpq_s32_f32, int32x4_t, float32x4_t)

/*
** test_vcvtpq_u32_f32:
**	fcvtpu	v0.4s, v0.4s
**	ret
*/
TEST_UNARY (vcvtpq_u32_f32, uint32x4_t, float32x4_t)

/*
** test_vcvtpq_s64_f64:
**	fcvtps	v0.2d, v0.2d
**	ret
*/
TEST_UNARY (vcvtpq_s64_f64, int64x2_t, float64x2_t)

/*
** test_vcvtpq_u64_f64:
**	fcvtpu	v0.2d, v0.2d
**	ret
*/
TEST_UNARY (vcvtpq_u64_f64, uint64x2_t, float64x2_t)

/*
** test_vcvtpq_u16_f16:
**	fcvtpu	v0.8h, v0.8h
**	ret
*/
TEST_UNARY (vcvtpq_u16_f16, uint16x8_t, float16x8_t)

/*
** test_vcvtpq_s16_f16:
**	fcvtps	v0.8h, v0.8h
**	ret
*/
TEST_UNARY (vcvtpq_s16_f16, int16x8_t, float16x8_t)