/* { dg-do compile } */
/* { dg-final { check-function-bodies "**" "" } } */

#include "arm_neon_test.h"

/*
** test_vcvts_s32_f32:
**	fcvtzs	w0, s0
**	ret
*/
TEST_UNARY (vcvts_s32_f32, int32_t, float32_t)

/*
** test_vcvts_u32_f32:
**	fcvtzu	w0, s0
**	ret
*/
TEST_UNARY (vcvts_u32_f32, uint32_t, float32_t)

/*
** test_vcvts_s64_f32:
**	fcvtzs	x0, s0
**	ret
*/
TEST_UNARY (vcvts_s64_f32, int64_t, float32_t)

/*
** test_vcvts_u64_f32:
**	fcvtzu	x0, s0
**	ret
*/
TEST_UNARY (vcvts_u64_f32, uint64_t, float32_t)

/*
** test_vcvts_f32_s32:
**	scvtf	s0, w0
**	ret
*/
TEST_UNARY (vcvts_f32_s32, float32_t, int32_t)

/*
** test_vcvts_f32_u32:
**	ucvtf	s0, w0
**	ret
*/
TEST_UNARY (vcvts_f32_u32, float32_t, uint32_t)

/*
** test_vcvtas_s32_f32:
**	fcvtas	w0, s0
**	ret
*/
TEST_UNARY (vcvtas_s32_f32, int32_t, float32_t)

/*
** test_vcvtas_u32_f32:
**	fcvtau	w0, s0
**	ret
*/
TEST_UNARY (vcvtas_u32_f32, uint32_t, float32_t)

/*
** test_vcvtas_s64_f32:
**	fcvtas	x0, s0
**	ret
*/
TEST_UNARY (vcvtas_s64_f32, int64_t, float32_t)

/*
** test_vcvtas_u64_f32:
**	fcvtau	x0, s0
**	ret
*/
TEST_UNARY (vcvtas_u64_f32, uint64_t, float32_t)

/*
** test_vcvtms_s32_f32:
**	fcvtms	w0, s0
**	ret
*/
TEST_UNARY (vcvtms_s32_f32, int32_t, float32_t)

/*
** test_vcvtms_u32_f32:
**	fcvtmu	w0, s0
**	ret
*/
TEST_UNARY (vcvtms_u32_f32, uint32_t, float32_t)

/*
** test_vcvtms_s64_f32:
**	fcvtms	x0, s0
**	ret
*/
TEST_UNARY (vcvtms_s64_f32, int64_t, float32_t)

/*
** test_vcvtms_u64_f32:
**	fcvtmu	x0, s0
**	ret
*/
TEST_UNARY (vcvtms_u64_f32, uint64_t, float32_t)

/*
** test_vcvtps_s32_f32:
**	fcvtps	w0, s0
**	ret
*/
TEST_UNARY (vcvtps_s32_f32, int32_t, float32_t)

/*
** test_vcvtps_u32_f32:
**	fcvtpu	w0, s0
**	ret
*/
TEST_UNARY (vcvtps_u32_f32, uint32_t, float32_t)

/*
** test_vcvtps_s64_f32:
**	fcvtps	x0, s0
**	ret
*/
TEST_UNARY (vcvtps_s64_f32, int64_t, float32_t)

/*
** test_vcvtps_u64_f32:
**	fcvtpu	x0, s0
**	ret
*/
TEST_UNARY (vcvtps_u64_f32, uint64_t, float32_t)

/*
** test_vcvtns_s32_f32:
**	fcvtns	w0, s0
**	ret
*/
TEST_UNARY (vcvtns_s32_f32, int32_t, float32_t)

/*
** test_vcvtns_u32_f32:
**	fcvtnu	w0, s0
**	ret
*/
TEST_UNARY (vcvtns_u32_f32, uint32_t, float32_t)

/*
** test_vcvtns_s64_f32:
**	fcvtns	x0, s0
**	ret
*/
TEST_UNARY (vcvtns_s64_f32, int64_t, float32_t)

/*
** test_vcvtns_u64_f32:
**	fcvtnu	x0, s0
**	ret
*/
TEST_UNARY (vcvtns_u64_f32, uint64_t, float32_t)
