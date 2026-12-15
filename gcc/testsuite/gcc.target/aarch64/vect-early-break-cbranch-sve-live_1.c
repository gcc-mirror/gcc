/* { dg-do compile { target aarch64_little_endian } } */
/* { dg-options "-O3 -march=armv8-a+sve -mautovec-preference=asimd-only" } */
/* { dg-final { check-function-bodies "**" "" } } */

short a[8], b[8];

/*
** foo:
**	...
**	cmpgt	(p[0-9]+)\.h, p[0-9]+/z, z[0-9]+\.h, z[0-9]+\.h
**	b\.(?:any|none)	[^\n]+
**	...
**	brkb	(p[0-9]+)\.b, p[0-9]+/z, \1\.b
**	...
**	cntp	x[0-9]+, p[0-9]+, \2\.h
**	...
*/
short
foo (void)
{
  for (unsigned short i = 0; i < 8; ++i)
    if (a[i] > b[i])
      return a[i];
  return 0;
}

/*
** bar:
**	...
**	cmpgt	(p[0-9]+)\.h, p[0-9]+/z, z[0-9]+\.h, z[0-9]+\.h
**	...
**	brkb	(p[0-9]+)\.b, p[0-9]+/z, \1\.b
**	...
**	cntp	x[0-9]+, p[0-9]+, \2\.h
**	...
*/
short
bar (void)
{
  for (unsigned short i = 0; i < 8; ++i)
    if (a[i] > b[i])
      return i;
  return 0;
}

/* The compare operands here are both Adv. SIMD arithmetic results.  */
short
first_sum_gt_diff (void)
{
  for (unsigned short i = 0; i < 8; ++i)
    if ((unsigned short) (a[i] + b[i]) > (unsigned short) (a[i] - b[i]))
      return i;
  return 0;
}

/* foo and bar should each use one signed SVE comparison.  */
/* { dg-final { scan-assembler-times {\tcmpgt\tp[0-9]+\.h,} 2 } } */
/* { dg-final { scan-assembler-times {\tcmp(hi|lo)\tp[0-9]+\.h,} 1 } } */
/* { dg-final { scan-assembler-not {\tcmgt\tv} } } */
/* { dg-final { scan-assembler-not {\taddhn\t} } } */
/* { dg-final { scan-assembler-not {\tld1rq[bhwd]\t} } } */
/* { dg-final { scan-assembler-not {\tdup\tz[0-9]+\.q,} } } */
