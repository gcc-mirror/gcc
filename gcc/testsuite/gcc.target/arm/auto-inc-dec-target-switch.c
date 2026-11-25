/* { dg-do compile } */
/* { dg-require-effective-target arm_arch_v4t_thumb_ok } */
/* { dg-options "-O2" } */
/* { dg-add-options arm_arch_v4t_thumb } */
/* { dg-add-options check_function_bodies } */
/* { dg-final { check-function-bodies "**" "" } } */

int
t1 (int *p, int n)
{
  int s = 0;
  while (n--)
    s += *p++;
  return s;
}

/*
** a32:
**	...
**	ldr	(r[0-9]+), \[r0, #8\]!
**	...
**	str	\1, \[r1, #4\]!
**	...
*/
__attribute__((target ("arm"))) void
a32 (int *p, int *q, int n)
{
  do
    {
      int v = p[2];
      p += 2;
      q[1] = v;
      q += 1;
    }
  while (--n);
}
