/* { dg-do compile } */
/* { dg-options "-O2 --save-temps -fno-schedule-insns2" } */
/* { dg-final { check-function-bodies "**" "" "" } } */

/*
** uadd:
**	lsl	w([0-9]+), w0, 16
**	adds	w([0-9]+), w\1, w1, lsl 16
**	csinv	w([0-9]+), w\2, wzr, cc
**	lsr	w0, w\3, 16
**	ret
*/

/*
** uadd2:
**	lsl	w([0-9]+), w0, 16
**	adds	w([0-9]+), w\1, w1, lsl 16
**	csinv	w([0-9]+), w\2, wzr, cc
**	lsr	w0, w\3, 16
**	ret
*/

/*
** usub:
**	lsl	w([0-9]+), w0, 16
**	subs	w([0-9]+), w\1, w1, lsl 16
**	csel	w([0-9]+), w\2, wzr, cs
**	lsr	w0, w\3, 16
**	ret
*/

#include <limits.h>

#define UT unsigned short
#define UMAX USHRT_MAX
#define UMIN 0

#include "saturating_arithmetic.inc"
