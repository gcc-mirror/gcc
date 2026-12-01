/* { dg-do compile } */
/* { dg-final { check-function-bodies "**" "" } } */

#include "arm_neon_test.h"

/*
** test_vcvt_f32_f16:
**	fcvtl	v0.4s, v0.4h
**	ret
*/
TEST_UNARY (vcvt_f32_f16, float32x4_t, float16x4_t)

/*
** test_vcvt_f64_f32:
**	fcvtl	v0.2d, v0.2s
**	ret
*/
TEST_UNARY (vcvt_f64_f32, float64x2_t, float32x2_t)

/*
** test_vcvt_f16_f32:
**	fcvtn	v0.4h, v0.4s
**	ret
*/
TEST_UNARY (vcvt_f16_f32, float16x4_t, float32x4_t)

/*
** test_vcvt_f32_f64:
**	fcvtn	v0.2s, v0.2d
**	ret
*/
TEST_UNARY (vcvt_f32_f64, float32x2_t, float64x2_t)

/*
** test_vcvt_high_f32_f16:
**	fcvtl2	v0.4s, v0.8h
**	ret
*/
TEST_UNARY (vcvt_high_f32_f16, float32x4_t, float16x8_t)

/*
** test_vcvt_high_f64_f32:
**	fcvtl2	v0.2d, v0.4s
**	ret
*/
TEST_UNARY (vcvt_high_f64_f32, float64x2_t, float32x4_t)

/*
** test_vcvt_high_f16_f32:
**	fcvtn2	v0.8h, v1.4s
**	ret
*/
TEST_BINARY (vcvt_high_f16_f32, float16x8_t, float16x4_t, float32x4_t)

/*
** test_vcvt_high_f32_f64:
**	fcvtn2	v0.4s, v1.2d
**	ret
*/
TEST_BINARY (vcvt_high_f32_f64, float32x4_t, float32x2_t, float64x2_t)

/*
** test_vcvtx_f32_f64:
**	fcvtxn	v0.2s, v0.2d
**	ret
*/
TEST_UNARY (vcvtx_f32_f64, float32x2_t, float64x2_t)

/*
** test_vcvtx_high_f32_f64:
**	fcvtxn2	v0.4s, v1.2d
**	ret
*/
TEST_BINARY (vcvtx_high_f32_f64, float32x4_t, float32x2_t, float64x2_t)

/*
** test_vcvtxd_f32_f64:
**	fcvtxn	s0, d0
**	ret
*/
TEST_UNARY (vcvtxd_f32_f64, float32_t, float64_t)

/*
** test_vcvt_bf16_f32:
**	bfcvtn	v0.4h, v0.4s
**	ret
*/
TEST_UNARY (vcvt_bf16_f32, bfloat16x4_t, float32x4_t)

/*
** test_vcvtq_high_bf16_f32:
**	bfcvtn2	v0.8h, v1.4s
**	ret
*/
TEST_BINARY (vcvtq_high_bf16_f32, bfloat16x8_t, bfloat16x8_t, float32x4_t)

/*
** test_vcvtq_low_bf16_f32:
**	bfcvtn	v0.4h, v0.4s
**	ret
*/
TEST_UNARY (vcvtq_low_bf16_f32, bfloat16x8_t, float32x4_t)

/*
** test_vcvt_f32_bf16:
**	shll	v0.4s, v0.4h, #16
**	ret
*/
TEST_UNARY (vcvt_f32_bf16, float32x4_t, bfloat16x4_t)

/*
** test_vcvtq_high_f32_bf16:
**	shll2	v0.4s, v0.8h, #16
**	ret
*/
TEST_UNARY (vcvtq_high_f32_bf16, float32x4_t, bfloat16x8_t)

/*
** test_vcvtq_low_f32_bf16:
**	shll	v0.4s, v0.4h, #16
**	ret
*/
TEST_UNARY (vcvtq_low_f32_bf16, float32x4_t, bfloat16x8_t)