/* { dg-do compile } */
/* { dg-options "-O3 -march=armv8-a" } */
/* { dg-final { check-function-bodies "**" "" "" } } */

#define N 1000
int a[N] = {0};
int b[N] = {0};

/*
** foo:
**	...
**	cmgt	v[0-9]+\.4s, v[0-9]+\.4s, v[0-9]+\.4s
**	addhn	v[0-9]+\.2s, v[0-9]+\.2d, v[0-9]+\.2d
**	fmov	x[0-9]+, d[0-9]+
**	cbn?z	x[0-9]+, \.L[0-9]+
**	...
**	and	x[0-9]+, x[0-9]+, 281479271743489
**	rbit	x[0-9]+, x[0-9]+
**	clz	x[0-9]+, x[0-9]+
**	lsr	x[0-9]+, x[0-9]+, 4
**	add	w0, w0, w[0-9]+
**	...
**	ret
*/
__attribute__ ((noipa, noinline))
int foo (void)
{
  for (int i = 0; i < N; i++)
    {
      if (a[i] > b[i])
	return i;
    }
  return 0;
}
