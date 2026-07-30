/* { dg-do compile } */
/* { dg-options "-O2 -ftree-vectorize --param=aarch64-autovec-preference=sve-only" } */
/* { dg-final { check-function-bodies "**" "" } } */

#include <stdint.h>

/* According to the default tuning model, the cost of this function is the same
   whether it is vectorized or not, therefore it is vectorised.  That decision
   is reached despite pessimistically allowing for predicate masks that are not
   ultimately produced as part of the vectorized code.  */

/*
** f:
**	ldr	(h[0-9]+), \[x1\]
**	str	\1, \[x0\]
**	ret
*/
void
f (uint8_t (*dst)[2], uint8_t (*__restrict src)[2])
{
  (*dst)[0] = (*src)[0];
  (*dst)[1] = (*src)[1];
}
