/* { dg-do compile } */
/* { dg-final { check-function-bodies "**" "" } } */

#include "arm_neon_test.h"

/*
** test_vcvtm_s32_f32:
**	fcvtms	v0.2s, v0.2s
**	ret
*/
TEST_UNARY (vcvtm_s32_f32, int32x2_t, float32x2_t)

/*
** test_vcvtm_u32_f32:
**	fcvtmu	v0.2s, v0.2s
**	ret
*/
TEST_UNARY (vcvtm_u32_f32, uint32x2_t, float32x2_t)

/*
** test_vcvtm_s64_f64:
**	fcvtms	x0, d0
**	fmov	d0, x0
**	ret
*/
TEST_UNARY (vcvtm_s64_f64, int64x1_t, float64x1_t)

/*
** test_vcvtm_u64_f64:
**	fcvtmu	x0, d0
**	fmov	d0, x0
**	ret
*/
TEST_UNARY (vcvtm_u64_f64, uint64x1_t, float64x1_t)

/*
** test_vcvtm_u16_f16:
**	fcvtmu	v0.4h, v0.4h
**	ret
*/
TEST_UNARY (vcvtm_u16_f16, uint16x4_t, float16x4_t)

/*
** test_vcvtm_s16_f16:
**	fcvtms	v0.4h, v0.4h
**	ret
*/
TEST_UNARY (vcvtm_s16_f16, int16x4_t, float16x4_t)

/*
** test_vcvtmq_s32_f32:
**	fcvtms	v0.4s, v0.4s
**	ret
*/
TEST_UNARY (vcvtmq_s32_f32, int32x4_t, float32x4_t)

/*
** test_vcvtmq_u32_f32:
**	fcvtmu	v0.4s, v0.4s
**	ret
*/
TEST_UNARY (vcvtmq_u32_f32, uint32x4_t, float32x4_t)

/*
** test_vcvtmq_s64_f64:
**	fcvtms	v0.2d, v0.2d
**	ret
*/
TEST_UNARY (vcvtmq_s64_f64, int64x2_t, float64x2_t)

/*
** test_vcvtmq_u64_f64:
**	fcvtmu	v0.2d, v0.2d
**	ret
*/
TEST_UNARY (vcvtmq_u64_f64, uint64x2_t, float64x2_t)

/*
** test_vcvtmq_u16_f16:
**	fcvtmu	v0.8h, v0.8h
**	ret
*/
TEST_UNARY (vcvtmq_u16_f16, uint16x8_t, float16x8_t)

/*
** test_vcvtmq_s16_f16:
**	fcvtms	v0.8h, v0.8h
**	ret
*/
TEST_UNARY (vcvtmq_s16_f16, int16x8_t, float16x8_t)