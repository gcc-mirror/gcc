/* { dg-do compile } */
/* { dg-options "-O2 --save-temps -fno-schedule-insns2" } */
/* { dg-final { check-function-bodies "**" "" "" } } */


/*
** uadd:
**	lsl	w([0-9]+), w0, 24
**	adds	w([0-9]+), w\1, w1, lsl 24
**	csinv	w([0-9]+), w\2, wzr, cc
**	lsr	w0, w\3, 24
**	ret
*/

/*
** uadd2:
**	lsl	w([0-9]+), w0, 24
**	adds	w([0-9]+), w\1, w1, lsl 24
**	csinv	w([0-9]+), w\2, wzr, cc
**	lsr	w0, w\3, 24
**	ret
*/

/*
** usub:
**	lsl	w([0-9]+), w0, 24
**	subs	w([0-9]+), w\1, w1, lsl 24
**	csel	w([0-9]+), w\2, wzr, cs
**	lsr	w0, w\3, 24
**	ret
*/

#include <limits.h>

#define UT unsigned char
#define UMAX UCHAR_MAX
#define UMIN 0

#include "saturating_arithmetic.inc"
