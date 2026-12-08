/* { dg-do compile } */
/* { dg-options "-O2 -march=z17" } */
/* { dg-final { check-function-bodies "**" "" "" } } */

/*
** compress:
**	bextg	(%r[0-9]+),%r2,%r3
**	popcnt	(%r[0-9]+),%r3,8
**	lcgr	(%r[0-9]+),\2
**	srlg	%r2,\1,0\(\3\)
**	br	%r14
*/

unsigned long
compress (unsigned long x, unsigned long m)
{
  return __builtin_bitcompressg (x, m);
}

/*
** expand:
**	popcnt	(%r[0-9]+),%r3,8
**	lcgr	(%r[0-9]+),\1
**	sllg	(%r[0-9]+),%r2,0\(\2\)
**	bdepg	%r2,\3,%r3
**	br	%r14
*/

unsigned long
expand (unsigned long x, unsigned long m)
{
  return __builtin_bitexpandg (x, m);
}
