/* { dg-do compile { target aarch64_little_endian } } */
/* { dg-options "-O3 -march=armv8-a+sve -mautovec-preference=asimd-only -fno-trapping-math" } */
/* { dg-final { check-function-bodies "**" "" } } */

float a[4], b[4];

/*
** first_gt:
**	...
**	fcmgt	(p[0-9]+)\.s, (p[0-9]+)/z, z[0-9]+\.s, z[0-9]+\.s
**	ptest	\2, \1\.b
**	b\.any	[^\n]+
**	...
**	brkb	(p[0-9]+)\.b, \2/z, \1\.b
**	cntp	x[0-9]+, \2, \3\.s
**	...
*/
float
first_gt (void)
{
  for (unsigned int i = 0; i < 4; ++i)
    if (a[i] > b[i])
      return a[i];
  return -1;
}

/* { dg-final { scan-assembler-not {\tfcmgt\tv|\tcmpne\tp} } } */
