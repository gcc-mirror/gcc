/* { dg-do compile } */
/* { dg-require-effective-target arm32 } */
/* { dg-options "-O2" } */
/* { dg-add-options check_function_bodies } */
/* { dg-final { check-function-bodies "**" "" } } */

#define W ((volatile unsigned int *) 0x20a04000)

/*
** st:
**	...
**	str	r1, \[r[0-9]+, r[0-9]+, lsl #2\]
**	bx	lr
*/
void
st (unsigned int i, unsigned int v)
{
  W[i >> 1] = v;
}

/*
** ld:
**	...
**	ldr	r0, \[r[0-9]+, r[0-9]+, lsl #2\]
**	bx	lr
*/
unsigned int
ld (unsigned int i)
{
  return W[i];
}
