/* { dg-do compile { target aarch64_asm_lut_ok } } */
/* { dg-options "-O3 -march=armv9-a+lut -mautovec-preference=asimd-only --param=aarch64-vect-unroll-limit=1" } */
/* { dg-final { check-function-bodies "**" "" "" } } */

#define N 1008

unsigned char a[N] = {0};
unsigned char b[N] = {0};
unsigned short c[N] = {0};
unsigned short d[N] = {0};

/*
** f1:
**	...
**	cmhi	v[0-9]+\.16b, v[0-9]+\.16b, v[0-9]+\.16b
**	...
**	addhn	v[0-9]+\.8b, v[0-9]+\.8h, v[0-9]+\.8h
**	fmov	x[0-9]+, d[0-9]+
**	...
**	luti4	v[0-9]+\.16b, \{v[0-9]+\.16b\}, v[0-9]+\[0\]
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
**	cmhi	v[0-9]+\.8h, v[0-9]+\.8h, v[0-9]+\.8h
**	...
**	addhn	v[0-9]+\.4h, v[0-9]+\.4s, v[0-9]+\.4s
**	...
**	fmov	x[0-9]+, d[0-9]+
**	...
**	madd	x[0-9]+, x[0-9]+, x[0-9]+, x[0-9]+
**	...
**	luti4	v[0-9]+\.16b, \{v[0-9]+\.16b\}, v[0-9]+\[0\]
**	fmov	w0, s[0-9]+
**	ret
**	...
*/
__attribute__ ((noipa, noinline))
unsigned short f2 (void)
{
  unsigned short res = 0;
  for (unsigned int i = 0; i < N; ++i)
    {
      unsigned short x = c[i] & d[i];
      res = x;
      if (x > 5)
	break;
    }
  return res;
}
