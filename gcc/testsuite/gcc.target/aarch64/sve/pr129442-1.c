/* { dg-do compile } */
/* { dg-additional-options "-O2 -fgimple" } */
/* PR tree-optimization/129442 */

#include <arm_sve.h>

/* Forwprop would crash with a MASK_LOAD without a lhs. */

void __GIMPLE(ssa, startwith("forwprop1"))
f(short *a, svbool_t pg, svint16_t b)
{
  __BB(2):
  .MASK_LOAD(a_1(D), _Literal(short*)16,  pg_2(D), b_3(D));
  return;
}
