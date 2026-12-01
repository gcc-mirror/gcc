/* { dg-do compile } */
/* { dg-final { check-function-bodies "**" "" } } */

#include "arm_neon_test.h"

/*
** test_vcvt_s32_f32:
**	fcvtzs	v0.2s, v0.2s
**	ret
*/
TEST_UNARY (vcvt_s32_f32, int32x2_t, float32x2_t)

/*
** test_vcvt_u32_f32:
**	fcvtzu	v0.2s, v0.2s
**	ret
*/
TEST_UNARY (vcvt_u32_f32, uint32x2_t, float32x2_t)

/*
** test_vcvt_s64_f64:
**	fcvtzs	d0, d0
**	ret
*/
TEST_UNARY (vcvt_s64_f64, int64x1_t, float64x1_t)

/*
** test_vcvt_u64_f64:
**	fcvtzu	d0, d0
**	ret
*/
TEST_UNARY (vcvt_u64_f64, uint64x1_t, float64x1_t)

/*
** test_vcvt_u16_f16:
**	fcvtzu	v0.4h, v0.4h
**	ret
*/
TEST_UNARY (vcvt_u16_f16, uint16x4_t, float16x4_t)

/*
** test_vcvt_s16_f16:
**	fcvtzs	v0.4h, v0.4h
**	ret
*/
TEST_UNARY (vcvt_s16_f16, int16x4_t, float16x4_t)

/*
** test_vcvt_f32_s32:
**	scvtf	v0.2s, v0.2s
**	ret
*/
TEST_UNARY (vcvt_f32_s32, float32x2_t, int32x2_t)

/*
** test_vcvt_f32_u32:
**	ucvtf	v0.2s, v0.2s
**	ret
*/
TEST_UNARY (vcvt_f32_u32, float32x2_t, uint32x2_t)

/*
** test_vcvt_f64_s64:
**	scvtf	d0, d0
**	ret
*/
TEST_UNARY (vcvt_f64_s64, float64x1_t, int64x1_t)

/*
** test_vcvt_f64_u64:
**	ucvtf	d0, d0
**	ret
*/
TEST_UNARY (vcvt_f64_u64, float64x1_t, uint64x1_t)

/*
** test_vcvt_f16_u16:
**	ucvtf	v0.4h, v0.4h
**	ret
*/
TEST_UNARY (vcvt_f16_u16, float16x4_t, uint16x4_t)

/*
** test_vcvt_f16_s16:
**	scvtf	v0.4h, v0.4h
**	ret
*/
TEST_UNARY (vcvt_f16_s16, float16x4_t, int16x4_t)

/*
** test_vcvtq_s32_f32:
**	fcvtzs	v0.4s, v0.4s
**	ret
*/
TEST_UNARY (vcvtq_s32_f32, int32x4_t, float32x4_t)

/*
** test_vcvtq_u32_f32:
**	fcvtzu	v0.4s, v0.4s
**	ret
*/
TEST_UNARY (vcvtq_u32_f32, uint32x4_t, float32x4_t)

/*
** test_vcvtq_s64_f64:
**	fcvtzs	v0.2d, v0.2d
**	ret
*/
TEST_UNARY (vcvtq_s64_f64, int64x2_t, float64x2_t)

/*
** test_vcvtq_u64_f64:
**	fcvtzu	v0.2d, v0.2d
**	ret
*/
TEST_UNARY (vcvtq_u64_f64, uint64x2_t, float64x2_t)

/*
** test_vcvtq_u16_f16:
**	fcvtzu	v0.8h, v0.8h
**	ret
*/
TEST_UNARY (vcvtq_u16_f16, uint16x8_t, float16x8_t)

/*
** test_vcvtq_s16_f16:
**	fcvtzs	v0.8h, v0.8h
**	ret
*/
TEST_UNARY (vcvtq_s16_f16, int16x8_t, float16x8_t)

/*
** test_vcvtq_f32_s32:
**	scvtf	v0.4s, v0.4s
**	ret
*/
TEST_UNARY (vcvtq_f32_s32, float32x4_t, int32x4_t)

/*
** test_vcvtq_f32_u32:
**	ucvtf	v0.4s, v0.4s
**	ret
*/
TEST_UNARY (vcvtq_f32_u32, float32x4_t, uint32x4_t)

/*
** test_vcvtq_f64_s64:
**	scvtf	v0.2d, v0.2d
**	ret
*/
TEST_UNARY (vcvtq_f64_s64, float64x2_t, int64x2_t)

/*
** test_vcvtq_f64_u64:
**	ucvtf	v0.2d, v0.2d
**	ret
*/
TEST_UNARY (vcvtq_f64_u64, float64x2_t, uint64x2_t)

/*
** test_vcvtq_f16_u16:
**	ucvtf	v0.8h, v0.8h
**	ret
*/
TEST_UNARY (vcvtq_f16_u16, float16x8_t, uint16x8_t)

/*
** test_vcvtq_f16_s16:
**	scvtf	v0.8h, v0.8h
**	ret
*/
TEST_UNARY (vcvtq_f16_s16, float16x8_t, int16x8_t)