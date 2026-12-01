/* { dg-do compile } */
/* { dg-options "-O2 -march=z13 -mzvector" } */
/* { dg-final { check-function-bodies "**" "" } } */

#include <vecintrin.h>

/* Mixing int and long long arguments used to ICE.  */

/*
** vec_load_pair_ll_int:
**	vlvgp	%v24,%r2,%r3
**	br	%r14
*/
vector long long
vec_load_pair_ll_int (long long s, int i)
{
  return vec_load_pair (s, i);
}

/*
** vec_load_pair_int_ll:
**	vlvgp	%v24,%r2,%r3
**	br	%r14
*/
vector long long
vec_load_pair_int_ll (int i, long long s)
{
  return vec_load_pair (i, s);
}

/*
** vec_load_pair_ull_int:
**	vlvgp	%v24,%r2,%r3
**	br	%r14
*/
vector unsigned long long
vec_load_pair_ull_int (unsigned long long ull, int i)
{
  return vec_load_pair (ull, i);
}

/*
** vec_load_pair_int_ull:
**	vlvgp	%v24,%r2,%r3
**	br	%r14
*/
vector unsigned long long
vec_load_pair_int_ull (int i, unsigned long long ull)
{
  return vec_load_pair (i, ull);
}

/*
** vec_load_pair_ull_uint:
**	vlvgp	%v24,%r2,%r3
**	br	%r14
*/
vector unsigned long long
vec_load_pair_ull_uint (unsigned long long ull, unsigned int ui)
{
  return vec_load_pair (ull, ui);
}

/*
** vec_load_pair_uint_ull:
**	vlvgp	%v24,%r2,%r3
**	br	%r14
*/
vector unsigned long long
vec_load_pair_uint_ull (unsigned int ui, unsigned long long ull)
{
  return vec_load_pair (ui, ull);
}
