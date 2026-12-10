/* { dg-do compile } */
/* { dg-options "-O3 -march=armv8-a" } */
/* { dg-final { check-function-bodies "**" "" "" } } */

#define N 1000
short a[N] = {0};
short b[N] = {0};

/*
** foo:
**	...
**	cmgt	v[0-9]+\.8h, v[0-9]+\.8h, v[0-9]+\.8h
**	addhn	v[0-9]+\.4h, v[0-9]+\.4s, v[0-9]+\.4s
**	fmov	x[0-9]+, d[0-9]+
**	cbn?z	x[0-9]+, \.L[0-9]+
**	...
**	and	x[0-9]+, x[0-9]+, 72340172838076673
**	rbit	x[0-9]+, x[0-9]+
**	clz	x[0-9]+, x[0-9]+
**	ubfx	x[0-9]+, x[0-9]+, 3, 32
**	add	w[0-9]+, w[0-9]+, w[0-9]+
**	and	w[0-9]+, w[0-9]+, 65535
**	ret
*/
__attribute__ ((noipa, noinline))
int foo (void)
{
  for (unsigned short i = 0; i < N; i++)
    {
      if (a[i] > b[i])
	return i;
    }
  return 0;
}

/* { dg-final { scan-assembler-not {\tldrsh\t} } } */
