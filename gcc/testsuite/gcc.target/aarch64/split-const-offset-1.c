/* { dg-do compile } */
/* { dg-require-effective-target lp64 } */
/* { dg-options "-O2" } */
/* { dg-final { check-function-bodies "**" "" "" } } */

/*
** st:
**	...
**	strb	w1, \[x0, x[0-9]+\]
**	ret
*/
void
st (char *p, char x)
{
  p[0x123456780] = x;
}

/*
** ld:
**	...
**	ldr	w0, \[x0, x[0-9]+\]
**	ret
*/
int
ld (int *p)
{
  return p[0x12345678];
}
