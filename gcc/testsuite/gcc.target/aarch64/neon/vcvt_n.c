/* { dg-do compile } */
/* { dg-final { check-function-bodies "**" "" } } */

#include "arm_neon_test.h"

/*
** test_vcvt_n_s32_f32_16:
**	fcvtzs	v0.2s, v0.2s, #16
**	ret
*/
TEST_UNARY_N (vcvt_n_s32_f32, int32x2_t, float32x2_t, 16)

/*
** test_vcvt_n_u32_f32_16:
**	fcvtzu	v0.2s, v0.2s, #16
**	ret
*/
TEST_UNARY_N (vcvt_n_u32_f32, uint32x2_t, float32x2_t, 16)

/*
** test_vcvt_n_s64_f64_16:
**	fcvtzs	d0, d0, #16
**	ret
*/
TEST_UNARY_N (vcvt_n_s64_f64, int64x1_t, float64x1_t, 16)

/*
** test_vcvt_n_u64_f64_16:
**	fcvtzu	d0, d0, #16
**	ret
*/
TEST_UNARY_N (vcvt_n_u64_f64, uint64x1_t, float64x1_t, 16)

/*
** test_vcvt_n_u16_f16_16:
**	fcvtzu	v0.4h, v0.4h, #16
**	ret
*/
TEST_UNARY_N (vcvt_n_u16_f16, uint16x4_t, float16x4_t, 16)

/*
** test_vcvt_n_s16_f16_16:
**	fcvtzs	v0.4h, v0.4h, #16
**	ret
*/
TEST_UNARY_N (vcvt_n_s16_f16, int16x4_t, float16x4_t, 16)

/*
** test_vcvt_n_f32_s32_16:
**	scvtf	v0.2s, v0.2s, #16
**	ret
*/
TEST_UNARY_N (vcvt_n_f32_s32, float32x2_t, int32x2_t, 16)

/*
** test_vcvt_n_f32_u32_16:
**	ucvtf	v0.2s, v0.2s, #16
**	ret
*/
TEST_UNARY_N (vcvt_n_f32_u32, float32x2_t, uint32x2_t, 16)

/*
** test_vcvt_n_f64_s64_16:
**	scvtf	d0, d0, #16
**	ret
*/
TEST_UNARY_N (vcvt_n_f64_s64, float64x1_t, int64x1_t, 16)

/*
** test_vcvt_n_f64_u64_16:
**	ucvtf	d0, d0, #16
**	ret
*/
TEST_UNARY_N (vcvt_n_f64_u64, float64x1_t, uint64x1_t, 16)

/*
** test_vcvt_n_f16_u16_16:
**	ucvtf	v0.4h, v0.4h, #16
**	ret
*/
TEST_UNARY_N (vcvt_n_f16_u16, float16x4_t, uint16x4_t, 16)

/*
** test_vcvt_n_f16_s16_16:
**	scvtf	v0.4h, v0.4h, #16
**	ret
*/
TEST_UNARY_N (vcvt_n_f16_s16, float16x4_t, int16x4_t, 16)

/*
** test_vcvtq_n_s32_f32_16:
**	fcvtzs	v0.4s, v0.4s, #16
**	ret
*/
TEST_UNARY_N (vcvtq_n_s32_f32, int32x4_t, float32x4_t, 16)

/*
** test_vcvtq_n_u32_f32_16:
**	fcvtzu	v0.4s, v0.4s, #16
**	ret
*/
TEST_UNARY_N (vcvtq_n_u32_f32, uint32x4_t, float32x4_t, 16)

/*
** test_vcvtq_n_s64_f64_16:
**	fcvtzs	v0.2d, v0.2d, #16
**	ret
*/
TEST_UNARY_N (vcvtq_n_s64_f64, int64x2_t, float64x2_t, 16)

/*
** test_vcvtq_n_u64_f64_16:
**	fcvtzu	v0.2d, v0.2d, #16
**	ret
*/
TEST_UNARY_N (vcvtq_n_u64_f64, uint64x2_t, float64x2_t, 16)

/*
** test_vcvtq_n_u16_f16_16:
**	fcvtzu	v0.8h, v0.8h, #16
**	ret
*/
TEST_UNARY_N (vcvtq_n_u16_f16, uint16x8_t, float16x8_t, 16)

/*
** test_vcvtq_n_s16_f16_16:
**	fcvtzs	v0.8h, v0.8h, #16
**	ret
*/
TEST_UNARY_N (vcvtq_n_s16_f16, int16x8_t, float16x8_t, 16)

/*
** test_vcvtq_n_f32_s32_16:
**	scvtf	v0.4s, v0.4s, #16
**	ret
*/
TEST_UNARY_N (vcvtq_n_f32_s32, float32x4_t, int32x4_t, 16)

/*
** test_vcvtq_n_f32_u32_16:
**	ucvtf	v0.4s, v0.4s, #16
**	ret
*/
TEST_UNARY_N (vcvtq_n_f32_u32, float32x4_t, uint32x4_t, 16)

/*
** test_vcvtq_n_f64_s64_16:
**	scvtf	v0.2d, v0.2d, #16
**	ret
*/
TEST_UNARY_N (vcvtq_n_f64_s64, float64x2_t, int64x2_t, 16)

/*
** test_vcvtq_n_f64_u64_16:
**	ucvtf	v0.2d, v0.2d, #16
**	ret
*/
TEST_UNARY_N (vcvtq_n_f64_u64, float64x2_t, uint64x2_t, 16)

/*
** test_vcvtq_n_f16_u16_16:
**	ucvtf	v0.8h, v0.8h, #16
**	ret
*/
TEST_UNARY_N (vcvtq_n_f16_u16, float16x8_t, uint16x8_t, 16)

/*
** test_vcvtq_n_f16_s16_16:
**	scvtf	v0.8h, v0.8h, #16
**	ret
*/
TEST_UNARY_N (vcvtq_n_f16_s16, float16x8_t, int16x8_t, 16)