/* { dg-do compile } */
/* { dg-options "-O3 -march=armv8-a" } */
/* { dg-final { check-function-bodies "**" "" "" } } */

#define N 1008

unsigned char a[N] = {0};
unsigned char b[N] = {0};
unsigned int c[N] = {0};
unsigned int d[N] = {0};

/*
** f1:
**	...
**	cmhi	v[0-9]+\.16b, v[0-9]+\.16b, v[0-9]+\.16b
**	addhn	v[0-9]+\.8b, v[0-9]+\.8h, v[0-9]+\.8h
**	fmov	x[0-9]+, d[0-9]+
**	cbz	x[0-9]+, \.L[0-9]+
**	...
**	tbl	v[0-9]+\.16b, \{v[0-9]+\.16b\}, v[0-9]+\.16b
**	fmov	w0, s[0-9]+
**	ret
**	...
*/
__attribute__ ((noipa, noinline))
unsigned char f1 (void)
{
  unsigned char res = 0;
  for (unsigned int i = 0; i < N; ++i)
    {
      unsigned char x = a[i] & b[i];
      res = x;
      if (x > 5)
	break;
    }
  return res;
}

/*
** f2:
**	...
**	cmhi	v[0-9]+\.4s, v[0-9]+\.4s, v[0-9]+\.4s
**	addhn	v[0-9]+\.2s, v[0-9]+\.2d, v[0-9]+\.2d
**	fmov	x[0-9]+, d[0-9]+
**	cbn?z	x[0-9]+, \.L[0-9]+
**	...
**	tbl	v[0-9]+\.16b, \{v[0-9]+\.16b\}, v[0-9]+\.16b
**	fmov	w0, s[0-9]+
**	ret
**	...
*/
__attribute__ ((noipa, noinline))
unsigned int f2 (void)
{
  unsigned int res = 0;
  for (unsigned int i = 0; i < 1000; ++i)
    {
      unsigned int x = c[i] & d[i];
      res = x;
      if (x > 5)
	break;
    }
  return res;
}
