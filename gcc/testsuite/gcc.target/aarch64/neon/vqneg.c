/* { dg-do compile } */
/* { dg-final { check-function-bodies "**" "" } } */

#include "arm_neon_test.h"

/*
** test_vqneg_s8:
** sqneg	v0\.8b, v0\.8b
** ret
*/
TEST_UNIFORM_UNARY (vqneg_s8, int8x8_t)

/*
** test_vqneg_s16:
** sqneg	v0\.4h, v0\.4h
** ret
*/
TEST_UNIFORM_UNARY (vqneg_s16, int16x4_t)

/*
** test_vqneg_s32:
** sqneg	v0\.2s, v0\.2s
** ret
*/
TEST_UNIFORM_UNARY (vqneg_s32, int32x2_t)

/*
** test_vqneg_s64:
** sqneg	d0, d0
** ret
*/
TEST_UNIFORM_UNARY (vqneg_s64, int64x1_t)

/*
** test_vqnegq_s8:
** sqneg	v0\.16b, v0\.16b
** ret
*/
TEST_UNIFORM_UNARY (vqnegq_s8, int8x16_t)

/*
** test_vqnegq_s16:
** sqneg	v0\.8h, v0\.8h
** ret
*/
TEST_UNIFORM_UNARY (vqnegq_s16, int16x8_t)

/*
** test_vqnegq_s32:
** sqneg	v0\.4s, v0\.4s
** ret
*/
TEST_UNIFORM_UNARY (vqnegq_s32, int32x4_t)

/*
** test_vqnegq_s64:
** sqneg	v0\.2d, v0\.2d
** ret
*/
TEST_UNIFORM_UNARY (vqnegq_s64, int64x2_t)

/*
** test_vqnegb_s8:
** dup	v([0-9]+)\.8b, w0
** sqneg	b([0-9]+), b\1
** umov	w0, v\2\.b\[0\]
** ret
*/
TEST_UNIFORM_UNARY (vqnegb_s8, int8_t)

/*
** test_vqnegh_s16:
** dup	v([0-9]+)\.4h, w0
** sqneg	h([0-9]+), h\1
** umov	w0, v\2\.h\[0\]
** ret
*/
TEST_UNIFORM_UNARY (vqnegh_s16, int16_t)

/*
** test_vqnegs_s32:
** fmov	(s[0-9]+), w0
** sqneg	s([0-9]+), \1
** fmov	w0, s\2
** ret
*/
TEST_UNIFORM_UNARY (vqnegs_s32, int32_t)

/*
** test_vqnegd_s64:
** fmov	(d[0-9]+), x0
** sqneg	d([0-9]+), \1
** fmov	x0, d\2
** ret
*/
TEST_UNIFORM_UNARY (vqnegd_s64, int64_t)
