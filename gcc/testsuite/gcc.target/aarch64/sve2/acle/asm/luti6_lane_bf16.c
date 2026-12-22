/* { dg-do assemble { target aarch64_asm_sve2p3_ok } } */
/* { dg-do compile { target { ! aarch64_asm_sve2p3_ok } } } */
/* { dg-final { check-function-bodies "**" "" "-DCHECK_ASM" } } */

#pragma GCC target "+sve2p3"
#include <arm_sve.h>
#include "test_sve_acle.h"
#ifdef STREAMING_COMPATIBLE
#pragma GCC target "+sme2p3"
#endif

/*
** luti6_lane_bf16_x2_min_idx_test:
**	luti6	z0\.h, \{z6\.h - z7\.h\}, z22\[0\]
**	ret
*/

TEST_1X2_NARROW (luti6_lane_bf16_x2_min_idx_test, svbfloat16_t,
		 svbfloat16x2_t, svuint8_t,
		z0 = svluti6_lane_bf16_x2 (z6, z22, 0),
		z0 = svluti6_lane (z6, z22, 0))

/*
** luti6_lane_bf16_x2_max_idx_test:
**	luti6	z0\.h, \{z6\.h - z7\.h\}, z22\[1\]
**	ret
*/

TEST_1X2_NARROW (luti6_lane_bf16_x2_max_idx_test, svbfloat16_t,
		 svbfloat16x2_t, svuint8_t,
		z0 = svluti6_lane_bf16_x2 (z6, z22, 1),
		z0 = svluti6_lane (z6, z22, 1))
