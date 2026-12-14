/* { dg-do compile } */
/* { dg-final { check-function-bodies "**" "" } } */

#include "arm_neon_test.h"

/*
** test_vaddlv_s8:
** saddlv	h([0-9]+), v0\.8b
** umov	w0, v\1\.h\[0\]
** ret
*/
TEST_UNARY (vaddlv_s8, int16_t, int8x8_t)

/*
** test_vaddlv_s16:
** saddlv	s([0-9]+), v0\.4h
** fmov	w0, s\1
** ret
*/
TEST_UNARY (vaddlv_s16, int32_t, int16x4_t)

/*
** test_vaddlv_s32:
** saddlp	v([0-9]+)\.1d, v0\.2s
** fmov	x0, d\1
** ret
*/
TEST_UNARY (vaddlv_s32, int64_t, int32x2_t)

/*
** test_vaddlv_u8:
** uaddlv	h([0-9]+), v0\.8b
** umov	w0, v\1\.h\[0\]
** ret
*/
TEST_UNARY (vaddlv_u8, uint16_t, uint8x8_t)

/*
** test_vaddlv_u16:
** uaddlv	s([0-9]+), v0\.4h
** fmov	w0, s\1
** ret
*/
TEST_UNARY (vaddlv_u16, uint32_t, uint16x4_t)

/*
** test_vaddlv_u32:
** uaddlp	v([0-9]+)\.1d, v0\.2s
** fmov	x0, d\1
** ret
*/
TEST_UNARY (vaddlv_u32, uint64_t, uint32x2_t)

/*
** test_vaddlvq_s8:
** saddlv	h([0-9]+), v0\.16b
** umov	w0, v\1\.h\[0\]
** ret
*/
TEST_UNARY (vaddlvq_s8, int16_t, int8x16_t)

/*
** test_vaddlvq_s16:
** saddlv	s([0-9]+), v0\.8h
** fmov	w0, s\1
** ret
*/
TEST_UNARY (vaddlvq_s16, int32_t, int16x8_t)

/*
** test_vaddlvq_s32:
** saddlv	d([0-9]+), v0\.4s
** fmov	x0, d\1
** ret
*/
TEST_UNARY (vaddlvq_s32, int64_t, int32x4_t)

/*
** test_vaddlvq_u8:
** uaddlv	h([0-9]+), v0\.16b
** umov	w0, v\1\.h\[0\]
** ret
*/
TEST_UNARY (vaddlvq_u8, uint16_t, uint8x16_t)

/*
** test_vaddlvq_u16:
** uaddlv	s([0-9]+), v0\.8h
** fmov	w0, s\1
** ret
*/
TEST_UNARY (vaddlvq_u16, uint32_t, uint16x8_t)

/*
** test_vaddlvq_u32:
** uaddlv	d([0-9]+), v0\.4s
** fmov	x0, d\1
** ret
*/
TEST_UNARY (vaddlvq_u32, uint64_t, uint32x4_t)
