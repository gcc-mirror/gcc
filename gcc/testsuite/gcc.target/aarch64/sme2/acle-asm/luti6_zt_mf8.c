/* { dg-do assemble { target aarch64_asm_sme2p3_ok } } */
/* { dg-do compile { target { ! aarch64_asm_sme2p3_ok } } } */
/* { dg-final { check-function-bodies "**" "" "-DCHECK_ASM" } } */

#pragma GCC target "+sme2p3"
#define SHARED_ZT0
#include "test_sme2_acle.h"

/*
** luti6_zt_mf8_test:
**	luti6	z1\.b, zt0, z0
**	ret
*/
TEST_XN_SINGLE (luti6_zt_mf8_test, svmfloat8_t, svuint8_t, z1,
		svluti6_zt_mf8 (0, z0), svluti6_zt_mf8 (0, z0))

/*
** luti6_zt_mf8_x4_test:
**	luti6	\{z0\.b - z3\.b\}, zt0, \{z4 - z6\}
**	ret
*/
TEST_DUAL_XN (luti6_zt_mf8_x4_test, svmfloat8x4_t, svuint8x3_t, z0,
	      svluti6_zt_mf8_x4 (0, z4), svluti6_zt_mf8_x4 (0, z4))
