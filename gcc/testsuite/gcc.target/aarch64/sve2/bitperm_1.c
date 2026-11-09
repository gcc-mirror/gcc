/* { dg-do compile } */
/* { dg-options "-O2 -march=armv9-a+sve2-bitperm" } */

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
compress32 (u32 x, u32 m)
{
  return __builtin_bitcompressg (x, m);
}

/*
** expand32:
**	fmov	s([0-9]+), w0
**	fmov	s([0-9]+), w1
**	bdep	z\1\.s, z\1\.s, z\2\.s
**	fmov	w0, s\1
**	ret
*/
u32
expand32 (u32 x, u32 m)
{
  return __builtin_bitexpandg (x, m);
}

/*
** compress64:
**	fmov	d([0-9]+), x0
**	fmov	d([0-9]+), x1
**	bext	z\1\.d, z\1\.d, z\2\.d
**	fmov	x0, d\1
**	ret
*/
u64
compress64 (u64 x, u64 m)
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
expand64 (u64 x, u64 m)
{
  return __builtin_bitexpandg (x, m);
}

/* Narrower types use the 32-bit instructions.  */

/*
** compress8:
**	and	w0, w0, 255
**	and	w1, w1, 255
**	fmov	s([0-9]+), w0
**	fmov	s([0-9]+), w1
**	bext	z\1\.s, z\1\.s, z\2\.s
**	fmov	w0, s\1
**	ret
*/
unsigned char
compress8 (unsigned char x, unsigned char m)
{
  return __builtin_bitcompressg (x, m);
}

/* { dg-final { check-function-bodies "**" "" } } */
