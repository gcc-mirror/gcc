/* { dg-do compile } */
/* { dg-final { check-function-bodies "**" "" } } */

#include "arm_neon_test.h"

/*
** test_vqabs_s8:
** sqabs	v0\.8b, v0\.8b
** ret
*/
TEST_UNIFORM_UNARY (vqabs_s8, int8x8_t)

/*
** test_vqabs_s16:
** sqabs	v0\.4h, v0\.4h
** ret
*/
TEST_UNIFORM_UNARY (vqabs_s16, int16x4_t)

/*
** test_vqabs_s32:
** sqabs	v0\.2s, v0\.2s
** ret
*/
TEST_UNIFORM_UNARY (vqabs_s32, int32x2_t)

/*
** test_vqabs_s64:
** sqabs	d0, d0
** ret
*/
TEST_UNIFORM_UNARY (vqabs_s64, int64x1_t)

/*
** test_vqabsq_s8:
** sqabs	v0\.16b, v0\.16b
** ret
*/
TEST_UNIFORM_UNARY (vqabsq_s8, int8x16_t)

/*
** test_vqabsq_s16:
** sqabs	v0\.8h, v0\.8h
** ret
*/
TEST_UNIFORM_UNARY (vqabsq_s16, int16x8_t)

/*
** test_vqabsq_s32:
** sqabs	v0\.4s, v0\.4s
** ret
*/
TEST_UNIFORM_UNARY (vqabsq_s32, int32x4_t)

/*
** test_vqabsq_s64:
** sqabs	v0\.2d, v0\.2d
** ret
*/
TEST_UNIFORM_UNARY (vqabsq_s64, int64x2_t)

/*
** test_vqabsb_s8:
** dup	v([0-9]+)\.8b, w0
** sqabs	b([0-9]+), b\1
** umov	w0, v\2\.b\[0\]
** ret
*/
TEST_UNIFORM_UNARY (vqabsb_s8, int8_t)

/*
** test_vqabsh_s16:
** dup	v([0-9]+)\.4h, w0
** sqabs	h([0-9]+), h\1
** umov	w0, v\2\.h\[0\]
** ret
*/
TEST_UNIFORM_UNARY (vqabsh_s16, int16_t)

/*
** test_vqabss_s32:
** fmov	(s[0-9]+), w0
** sqabs	s([0-9]+), \1
** fmov	w0, s\2
** ret
*/
TEST_UNIFORM_UNARY (vqabss_s32, int32_t)

/*
** test_vqabsd_s64:
** fmov	(d[0-9]+), x0
** sqabs	d([0-9]+), \1
** fmov	x0, d\2
** ret
*/
TEST_UNIFORM_UNARY (vqabsd_s64, int64_t)
