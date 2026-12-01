/* { dg-do compile } */
/* { dg-final { check-function-bodies "**" "" } } */

#include "arm_neon_test.h"

/*
** test_vcvtd_s32_f64:
**	fcvtzs	w0, d0
**	ret
*/
TEST_UNARY (vcvtd_s32_f64, int32_t, float64_t)

/*
** test_vcvtd_u32_f64:
**	fcvtzu	w0, d0
**	ret
*/
TEST_UNARY (vcvtd_u32_f64, uint32_t, float64_t)

/*
** test_vcvtd_s64_f64:
**	fcvtzs	x0, d0
**	ret
*/
TEST_UNARY (vcvtd_s64_f64, int64_t, float64_t)

/*
** test_vcvtd_u64_f64:
**	fcvtzu	x0, d0
**	ret
*/
TEST_UNARY (vcvtd_u64_f64, uint64_t, float64_t)

/*
** test_vcvtd_f64_s64:
**	scvtf	d0, x0
**	ret
*/
TEST_UNARY (vcvtd_f64_s64, float64_t, int64_t)

/*
** test_vcvtd_f64_u64:
**	ucvtf	d0, x0
**	ret
*/
TEST_UNARY (vcvtd_f64_u64, float64_t, uint64_t)

/*
** test_vcvtad_s32_f64:
**	fcvtas	w0, d0
**	ret
*/
TEST_UNARY (vcvtad_s32_f64, int32_t, float64_t)

/*
** test_vcvtad_u32_f64:
**	fcvtau	w0, d0
**	ret
*/
TEST_UNARY (vcvtad_u32_f64, uint32_t, float64_t)

/*
** test_vcvtad_s64_f64:
**	fcvtas	x0, d0
**	ret
*/
TEST_UNARY (vcvtad_s64_f64, int64_t, float64_t)

/*
** test_vcvtad_u64_f64:
**	fcvtau	x0, d0
**	ret
*/
TEST_UNARY (vcvtad_u64_f64, uint64_t, float64_t)

/*
** test_vcvtmd_s32_f64:
**	fcvtms	w0, d0
**	ret
*/
TEST_UNARY (vcvtmd_s32_f64, int32_t, float64_t)

/*
** test_vcvtmd_u32_f64:
**	fcvtmu	w0, d0
**	ret
*/
TEST_UNARY (vcvtmd_u32_f64, uint32_t, float64_t)

/*
** test_vcvtmd_s64_f64:
**	fcvtms	x0, d0
**	ret
*/
TEST_UNARY (vcvtmd_s64_f64, int64_t, float64_t)

/*
** test_vcvtmd_u64_f64:
**	fcvtmu	x0, d0
**	ret
*/
TEST_UNARY (vcvtmd_u64_f64, uint64_t, float64_t)

/*
** test_vcvtpd_s32_f64:
**	fcvtps	w0, d0
**	ret
*/
TEST_UNARY (vcvtpd_s32_f64, int32_t, float64_t)

/*
** test_vcvtpd_u32_f64:
**	fcvtpu	w0, d0
**	ret
*/
TEST_UNARY (vcvtpd_u32_f64, uint32_t, float64_t)

/*
** test_vcvtpd_s64_f64:
**	fcvtps	x0, d0
**	ret
*/
TEST_UNARY (vcvtpd_s64_f64, int64_t, float64_t)

/*
** test_vcvtpd_u64_f64:
**	fcvtpu	x0, d0
**	ret
*/
TEST_UNARY (vcvtpd_u64_f64, uint64_t, float64_t)

/*
** test_vcvtnd_s32_f64:
**	fcvtns	w0, d0
**	ret
*/
TEST_UNARY (vcvtnd_s32_f64, int32_t, float64_t)

/*
** test_vcvtnd_u32_f64:
**	fcvtnu	w0, d0
**	ret
*/
TEST_UNARY (vcvtnd_u32_f64, uint32_t, float64_t)

/*
** test_vcvtnd_s64_f64:
**	fcvtns	x0, d0
**	ret
*/
TEST_UNARY (vcvtnd_s64_f64, int64_t, float64_t)

/*
** test_vcvtnd_u64_f64:
**	fcvtnu	x0, d0
**	ret
*/
TEST_UNARY (vcvtnd_u64_f64, uint64_t, float64_t)
