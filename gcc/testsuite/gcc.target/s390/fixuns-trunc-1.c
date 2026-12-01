/* { dg-do compile } */
/* { dg-options "-O2 -march=z13 -dp" } */
/* { dg-final { check-function-bodies "**" "" "" } } */

/* Test insn *fixuns_trunc<mode><toint>2_z13.  */

/*
** flt:
**	clfebr	%r2,5,%f0,0	.*\*fixuns_truncsfsi2_z13.*
**	llgfr	%r2,%r2	.*
**	br	%r14	.*
*/

__attribute__ ((target ("arch=z15")))
unsigned int
flt (float x)
{
  return x;
}

/*
** dbl:
**	clgdbr	%r2,5,%f0,0	.*\*fixuns_truncdfdi2_z13.*
**	br	%r14	.*
*/

unsigned long
dbl (double x)
{
  return x;
}
