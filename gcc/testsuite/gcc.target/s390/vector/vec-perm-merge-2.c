/* { dg-do compile } */
/* { dg-options "-O2 -march=z13" } */
/* { dg-final { check-function-bodies "**" "" "" } } */

typedef unsigned char v16qi __attribute__ ((vector_size (16)));
typedef unsigned short v8hi __attribute__ ((vector_size (16)));
typedef unsigned int v4si __attribute__ ((vector_size (16)));
typedef unsigned long long v2di __attribute__ ((vector_size (16)));

/*
** test_hi_di:
**	vmrhg	%v24,%v24,%v26
**	br	%r14
*/
v2di
test_hi_di (v2di x, v2di y)
{
  return __builtin_shuffle (x, y, (v2di) { 0, 2 });
}

/*
** test_hi_di_swap:
**	vmrhg	%v24,%v26,%v24
**	br	%r14
*/
v2di
test_hi_di_swap (v2di x, v2di y)
{
  return __builtin_shuffle (x, y, (v2di) { 2, 0 });
}

/*
** test_lo_di:
**	vmrlg	%v24,%v24,%v26
**	br	%r14
*/
v2di
test_lo_di (v2di x, v2di y)
{
  return __builtin_shuffle (x, y, (v2di) { 1, 3 });
}

/*
** test_lo_di_swap:
**	vmrlg	%v24,%v26,%v24
**	br	%r14
*/
v2di
test_lo_di_swap (v2di x, v2di y)
{
  return __builtin_shuffle (x, y, (v2di) { 3, 1 });
}

/*
** test_hi_si:
**	vmrhf	%v24,%v24,%v26
**	br	%r14
*/
v4si
test_hi_si (v4si x, v4si y)
{
  return __builtin_shuffle (x, y, (v4si) { 0, 4, 1, 5 });
}

/*
** test_hi_si_swap:
**	vmrhf	%v24,%v26,%v24
**	br	%r14
*/
v4si
test_hi_si_swap (v4si x, v4si y)
{
  return __builtin_shuffle (x, y, (v4si) { 4, 0, 5, 1 });
}

/*
** test_lo_si:
**	vmrlf	%v24,%v24,%v26
**	br	%r14
*/
v4si
test_lo_si (v4si x, v4si y)
{
  return __builtin_shuffle (x, y, (v4si) { 2, 6, 3, 7 });
}

/*
** test_lo_si_swap:
**	vmrlf	%v24,%v26,%v24
**	br	%r14
*/
v4si
test_lo_si_swap (v4si x, v4si y)
{
  return __builtin_shuffle (x, y, (v4si) { 6, 2, 7, 3 });
}

/*
** test_hi_hi:
**	vmrhh	%v24,%v24,%v26
**	br	%r14
*/
v8hi
test_hi_hi (v8hi x, v8hi y)
{
  return __builtin_shuffle (x, y, (v8hi) { 0, 8, 1, 9, 2, 10, 3, 11 });
}

/*
** test_hi_hi_swap:
**	vmrhh	%v24,%v26,%v24
**	br	%r14
*/
v8hi
test_hi_hi_swap (v8hi x, v8hi y)
{
  return __builtin_shuffle (x, y, (v8hi) { 8, 0, 9, 1, 10, 2, 11, 3 });
}

/*
** test_lo_hi:
**	vmrlh	%v24,%v24,%v26
**	br	%r14
*/
v8hi
test_lo_hi (v8hi x, v8hi y)
{
  return __builtin_shuffle (x, y, (v8hi) { 4, 12, 5, 13, 6, 14, 7, 15 });
}

/*
** test_lo_hi_swap:
**	vmrlh	%v24,%v26,%v24
**	br	%r14
*/
v8hi
test_lo_hi_swap (v8hi x, v8hi y)
{
  return __builtin_shuffle (x, y, (v8hi) { 12, 4, 13, 5, 14, 6, 15, 7 });
}

/*
** test_hi_qi:
**	vmrhb	%v24,%v24,%v26
**	br	%r14
*/
v16qi
test_hi_qi (v16qi x, v16qi y)
{
  return __builtin_shuffle (x, y, (v16qi) { 0, 16, 1, 17, 2, 18, 3, 19,
					    4, 20, 5, 21, 6, 22, 7, 23 });
}

/*
** test_hi_qi_swap:
**	vmrhb	%v24,%v26,%v24
**	br	%r14
*/
v16qi
test_hi_qi_swap (v16qi x, v16qi y)
{
  return __builtin_shuffle (x, y, (v16qi) { 16, 0, 17, 1, 18, 2, 19, 3,
					    20, 4, 21, 5, 22, 6, 23, 7 });
}

/*
** test_lo_qi:
**	vmrlb	%v24,%v24,%v26
**	br	%r14
*/
v16qi
test_lo_qi (v16qi x, v16qi y)
{
  return __builtin_shuffle (x, y, (v16qi) { 8, 24, 9, 25, 10, 26, 11, 27,
					    12, 28, 13, 29, 14, 30, 15, 31 });
}

/*
** test_lo_qi_swap:
**	vmrlb	%v24,%v26,%v24
**	br	%r14
*/
v16qi
test_lo_qi_swap (v16qi x, v16qi y)
{
  return __builtin_shuffle (x, y, (v16qi) { 24, 8, 25, 9, 26, 10, 27, 11,
					    28, 12, 29, 13, 30, 14, 31, 15 });
}
