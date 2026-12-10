/* { dg-do compile { target aarch64_asm_sve_ok } } */
/* { dg-options "-O2 -ftree-vectorize -march=armv8-a+sve -msve-vector-bits=scalable --param=aarch64-autovec-preference=sve-only" } */
/* { dg-final { check-function-bodies "**" "" "" } } */

#define N 1024

/*
** f:
**	...
**	cmpne	p[0-9]+\.s, p[0-9]+/z, z[0-9]+\.s, #0
**	...
**	cmplt	p[0-9]+\.s, p[0-9]+/z, z[0-9]+\.s, z[0-9]+\.s
**	...
**	st1w	z[0-9]+\.s, p[0-9]+, \[x[0-9]+, x[0-9]+, lsl 2\]
**	...
**	whilelo	p[0-9]+\.s, w[0-9]+, w[0-9]+
**	...
*/
void __attribute__ ((noipa))
f (int *__restrict a, int *__restrict b, int *__restrict c,
   int *__restrict d)
{
  for (int i = 0; i < N; ++i)
    if (c[i] != 0 && a[i] < b[i])
      d[i] = a[i];
}
