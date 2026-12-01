/* { dg-do compile } */
/* { dg-final { check-function-bodies "**" "" } } */

#include "arm_neon_test.h"

/*
** test_vcvta_s32_f32:
**	fcvtas	v0.2s, v0.2s
**	ret
*/
TEST_UNARY (vcvta_s32_f32, int32x2_t, float32x2_t)

/*
** test_vcvta_u32_f32:
**	fcvtau	v0.2s, v0.2s
**	ret
*/
TEST_UNARY (vcvta_u32_f32, uint32x2_t, float32x2_t)

/*
** test_vcvta_s64_f64:
**	fcvtas	x0, d0
**	fmov	d0, x0
**	ret
*/
TEST_UNARY (vcvta_s64_f64, int64x1_t, float64x1_t)

/*
** test_vcvta_u64_f64:
**	fcvtau	x0, d0
**	fmov	d0, x0
**	ret
*/
TEST_UNARY (vcvta_u64_f64, uint64x1_t, float64x1_t)

/*
** test_vcvta_u16_f16:
**	fcvtau	v0.4h, v0.4h
**	ret
*/
TEST_UNARY (vcvta_u16_f16, uint16x4_t, float16x4_t)

/*
** test_vcvta_s16_f16:
**	fcvtas	v0.4h, v0.4h
**	ret
*/
TEST_UNARY (vcvta_s16_f16, int16x4_t, float16x4_t)

/*
** test_vcvtaq_s32_f32:
**	fcvtas	v0.4s, v0.4s
**	ret
*/
TEST_UNARY (vcvtaq_s32_f32, int32x4_t, float32x4_t)

/*
** test_vcvtaq_u32_f32:
**	fcvtau	v0.4s, v0.4s
**	ret
*/
TEST_UNARY (vcvtaq_u32_f32, uint32x4_t, float32x4_t)

/*
** test_vcvtaq_s64_f64:
**	fcvtas	v0.2d, v0.2d
**	ret
*/
TEST_UNARY (vcvtaq_s64_f64, int64x2_t, float64x2_t)

/*
** test_vcvtaq_u64_f64:
**	fcvtau	v0.2d, v0.2d
**	ret
*/
TEST_UNARY (vcvtaq_u64_f64, uint64x2_t, float64x2_t)

/*
** test_vcvtaq_u16_f16:
**	fcvtau	v0.8h, v0.8h
**	ret
*/
TEST_UNARY (vcvtaq_u16_f16, uint16x8_t, float16x8_t)

/*
** test_vcvtaq_s16_f16:
**	fcvtas	v0.8h, v0.8h
**	ret
*/
TEST_UNARY (vcvtaq_s16_f16, int16x8_t, float16x8_t)