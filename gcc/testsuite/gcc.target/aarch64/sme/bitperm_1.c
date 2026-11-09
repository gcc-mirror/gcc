/* { dg-do compile } */
/* { dg-options "-O2 -march=armv9-a+sme2+ssve-bitperm" } */

typedef unsigned int u32;
typedef unsigned long long u64;

/*
** compress32:
**	fmov	s([0-9]+), w0
**	fmov	s([0-9]+), w1
**	bext	z\1\.s, z\1\.s, z\2\.s
**	fmov	w0, s\1
**	ret
*/
u32
compress32 (u32 x, u32 m) [[arm::streaming]]
{
  return __builtin_bitcompressg (x, m);
}

/*
** expand64:
**	fmov	d([0-9]+), x0
**	fmov	d([0-9]+), x1
**	bdep	z\1\.d, z\1\.d, z\2\.d
**	fmov	x0, d\1
**	ret
*/
u64
expand64 (u64 x, u64 m) [[arm::streaming]]
{
  return __builtin_bitexpandg (x, m);
}

/* { dg-final { check-function-bodies "**" "" } } */
