/* { dg-do compile } */
/* { dg-options "-O2 -mlsx" } */
/* { dg-final { check-function-bodies "**" "" } } */

/*
** foo1:
** 	bstrpick\.d	\$r4,\$r4,31,0
** 	movgr2fr\.d	\$f0,\$r4
** 	ffint\.d\.l	\$f0,\$f0
** 	jr	\$r1
*/
double
foo1 (unsigned int a)
{
  return (double)a;
}

/*
** foo2:
** 	vreplgr2vr\.d	\$vr0,\$r4
** 	vffint\.d\.lu	\$vr0,\$vr0
** 	jr	\$r1
*/
double
foo2 (unsigned long a)
{
  return (double)a;
}
