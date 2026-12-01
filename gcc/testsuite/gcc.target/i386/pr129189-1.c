/* PR target/129189 */
/* { dg-do run } */
/* { dg-options "-O2 -fgimple -msse2 -mfpmath=sse" } */
/* { dg-require-effective-target sse2 } */

/* -(-fabs (x)) is folded to fabs (x) before RTL.  Start at expand to
   check that combine does not turn it into fabs (x) with the sign mask
   of the negation.  */

#include "sse2-check.h"

#define F(T, N)						\
T __GIMPLE (ssa,startwith("expand")) __attribute__((noipa))	\
N (T x)							\
{							\
  T t1;							\
  T t2;							\
  T t3;							\
  __BB(2):						\
  t1 = __ABS x_1(D);					\
  t2 = -t1;						\
  t3 = -t2;						\
  return t3;						\
}

F (float, f)
F (double, d)
F (__float128, q)

static void
sse2_test (void)
{
  if (f (3.5f) != 3.5f || f (-3.5f) != 3.5f)
    abort ();
  if (d (3.5) != 3.5 || d (-3.5) != 3.5)
    abort ();
  if (q (3.5Q) != 3.5Q || q (-3.5Q) != 3.5Q)
    abort ();
}
