/* A valid offset stays in the address.  */
/* { dg-do compile } */
/* { dg-require-effective-target arm32 } */
/* { dg-options "-O2" } */
/* { dg-add-options check_function_bodies } */
/* { dg-final { check-function-bodies "**" "" } } */

struct s { char pad[0x300]; unsigned int t[256]; };

/*
** st:
**	...
**	str	r1, \[r[0-9]+, #1024\]
**	bx	lr
*/
void
st (unsigned char *q, unsigned int v)
{
  ((volatile struct s *) 0x100)->t[*q] = v;
}
