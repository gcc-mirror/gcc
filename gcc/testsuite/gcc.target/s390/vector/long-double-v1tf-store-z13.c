/* TF mode values reside in FPR pairs on z13.  Make sure that indeed two stores
   are emitted and that no vst is used.  */

/* { dg-do compile } */
/* { dg-options "-O2 -march=z13" } */
/* { dg-final { check-function-bodies "**" "" "" } } */
/* { dg-final { scan-assembler-not "\tvst\t" } } */

typedef long double v1tf __attribute__ ((vector_size (16)));

struct __attribute__ ((packed)) s
{
  char pad[4090];
  v1tf v;
};

/*
** store:
**	...
**	(
**	std	%f0,0\(%r2\)
**	...
**	std	%f2,8\(%r2\)
**	|
**	std	%f2,8\(%r2\)
**	...
**	std	%f0,0\(%r2\)
**	)
**	br	%r14
*/

void
store (v1tf *p, long double *x)
{
  long double y = *x * *x;
  *p = (v1tf){ y };
}

/*
** store_long_disp:
**	...
**	(
**	std	%f0,4090\(%r2\)
**	...
**	stdy	%f2,4098\(%r2\)
**	|
**	stdy	%f2,4098\(%r2\)
**	...
**	std	%f0,4090\(%r2\)
**	)
**	br	%r14
*/

void
store_long_disp (struct s *p, long double *x)
{
  long double y = *x * *x;
  p->v = (v1tf){ y };
}

/*
** store_indexed:
**	...
**	sllg	(%r[0-9]+),%r3,4
**	...
**	(
**	std	%f0,0\(\1,%r2\)
**	...
**	std	%f2,8\(\1,%r2\)
**	|
**	std	%f2,8\(\1,%r2\)
**	...
**	std	%f0,0\(\1,%r2\)
**	)
**	br	%r14
*/

void
store_indexed (v1tf *p, long i, long double *x)
{
  long double y = *x * *x;
  p[i] = (v1tf){ y };
}
