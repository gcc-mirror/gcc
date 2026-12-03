/* { dg-do compile } */
/* { dg-require-effective-target aarch64_mbig_endian } */
/* { dg-options "-O2 -mbig-endian -ffreestanding" } */
/* { dg-final { check-function-bodies "**" "" } } */

#include "vec-set-sub64-1.c"

/*
** set_v2hi:
**	bfi	w0, w1, 0, 16
**	ret
*/

/*
** set_v4qi:
**	bfi	w0, w1, 8, 8
**	ret
*/
