/* { dg-do assemble { target aarch64_asm_sve2p3_ok } } */
/* { dg-do compile { target { ! aarch64_asm_sve2p3_ok } } } */
/* { dg-final { check-function-bodies "**" "" "-DCHECK_ASM" } } */
/* { dg-skip-if "" { *-*-* } { "-DSTREAMING_COMPATIBLE" } { "" } } */

#pragma GCC target "+sve2p3"
#include <arm_sve.h>
#include "test_sve_acle.h"

/*
** luti6_mf8_x2_test:
**	luti6	z0\.b, \{z6\.b - z7\.b\}, z22
**	ret
*/

TEST_1X2_NARROW (luti6_mf8_x2_test, svmfloat8_t,
		 svmfloat8x2_t, svuint8_t,
		z0 = svluti6_mf8_x2 (z6, z22),
		z0 = svluti6 (z6, z22))
