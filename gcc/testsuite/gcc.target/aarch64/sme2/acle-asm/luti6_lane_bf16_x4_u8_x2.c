/* { dg-do assemble { target aarch64_asm_sme2p3_ok } } */
/* { dg-do compile { target { ! aarch64_asm_sme2p3_ok } } } */
/* { dg-final { check-function-bodies "**" "" "-DCHECK_ASM" } } */

#pragma GCC target "+sme2p3"
#define SHARED_ZT0
#include "test_sme2_acle.h"

/*
** luti6_lane_bf16_x4_u8_x2_min_test:
**	luti6	\{z0\.h - z3\.h\}, \{z16\.h - z17\.h\}, \{z22 - z23\}\[0\]
**	ret
*/
TEST_1X2_NARROW (luti6_lane_bf16_x4_u8_x2_min_test, svbfloat16x4_t, svbfloat16x2_t,
		 svuint8x2_t,
		 z0 = svluti6_lane_bf16_x4_bf16_x2_u8_x2 (z16, z22, 0),
		 z0 = svluti6_lane_bf16_x4 (z16, z22, 0))

/*
** luti6_lane_bf16_x4_u8_x2_max_test:
**	luti6	\{z0\.h - z3\.h\}, \{z16\.h - z17\.h\}, \{z22 - z23\}\[1\]
**	ret
*/
TEST_1X2_NARROW (luti6_lane_bf16_x4_u8_x2_max_test, svbfloat16x4_t, svbfloat16x2_t,
		 svuint8x2_t,
		 z0 = svluti6_lane_bf16_x4_bf16_x2_u8_x2 (z16, z22, 1),
		 z0 = svluti6_lane_bf16_x4 (z16, z22, 1))
