/* { dg-do compile { target aarch64_little_endian } } */
/* { dg-options "-O2 -march=armv8-a+sve -msve-vector-bits=scalable -fgimple -ftrapping-math -fsignaling-nans" } */
/* { dg-final { check-function-bodies "**" "" } } */

typedef double v2df __attribute__ ((vector_size (16)));
typedef long long v2di __attribute__ ((vector_size (16)));

static inline __attribute__ ((always_inline)) unsigned long
__GIMPLE (ssa) first_active (v2di mask)
{
  unsigned long index;

  __BB(2):
  index_2 = .INDEX_FIRST_ACTIVE (mask_1(D));
  return index_2;
}

/* Only the low two doubles may raise an exception.  */
/*
** first_eq_zero:
**	ptrue	(p[0-9]+)\.d, vl2
**	fcmeq	(p[0-9]+)\.d, \1/z, z0\.d, #0\.0
**	brkb	(p[0-9]+)\.b, \1/z, \2\.b
**	cntp	x0, \1, \3\.d
**	ret
*/
unsigned long
first_eq_zero (v2df a)
{
  return first_active (a == 0);
}
