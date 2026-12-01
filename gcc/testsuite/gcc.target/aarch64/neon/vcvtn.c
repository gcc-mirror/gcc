/* { dg-do compile } */
/* { dg-final { check-function-bodies "**" "" } } */

#include "arm_neon_test.h"

/*
** test_vcvtn_s32_f32:
**	fcvtns	v0.2s, v0.2s
**	ret
*/
TEST_UNARY (vcvtn_s32_f32, int32x2_t, float32x2_t)

/*
** test_vcvtn_u32_f32:
**	fcvtnu	v0.2s, v0.2s
**	ret
*/
TEST_UNARY (vcvtn_u32_f32, uint32x2_t, float32x2_t)

/*
** test_vcvtn_s64_f64:
**	fcvtns	x0, d0
**	fmov	d0, x0
**	ret
*/
TEST_UNARY (vcvtn_s64_f64, int64x1_t, float64x1_t)

/*
** test_vcvtn_u64_f64:
**	fcvtnu	x0, d0
**	fmov	d0, x0
**	ret
*/
TEST_UNARY (vcvtn_u64_f64, uint64x1_t, float64x1_t)

/*
** test_vcvtn_u16_f16:
**	fcvtnu	v0.4h, v0.4h
**	ret
*/
TEST_UNARY (vcvtn_u16_f16, uint16x4_t, float16x4_t)

/*
** test_vcvtn_s16_f16:
**	fcvtns	v0.4h, v0.4h
**	ret
*/
TEST_UNARY (vcvtn_s16_f16, int16x4_t, float16x4_t)

/*
** test_vcvtnq_s32_f32:
**	fcvtns	v0.4s, v0.4s
**	ret
*/
TEST_UNARY (vcvtnq_s32_f32, int32x4_t, float32x4_t)

/*
** test_vcvtnq_u32_f32:
**	fcvtnu	v0.4s, v0.4s
**	ret
*/
TEST_UNARY (vcvtnq_u32_f32, uint32x4_t, float32x4_t)

/*
** test_vcvtnq_s64_f64:
**	fcvtns	v0.2d, v0.2d
**	ret
*/
TEST_UNARY (vcvtnq_s64_f64, int64x2_t, float64x2_t)

/*
** test_vcvtnq_u64_f64:
**	fcvtnu	v0.2d, v0.2d
**	ret
*/
TEST_UNARY (vcvtnq_u64_f64, uint64x2_t, float64x2_t)

/*
** test_vcvtnq_u16_f16:
**	fcvtnu	v0.8h, v0.8h
**	ret
*/
TEST_UNARY (vcvtnq_u16_f16, uint16x8_t, float16x8_t)

/*
** test_vcvtnq_s16_f16:
**	fcvtns	v0.8h, v0.8h
**	ret
*/
TEST_UNARY (vcvtnq_s16_f16, int16x8_t, float16x8_t)