/* { dg-do run } */
/* { dg-add-options vect_early_break } */
/* { dg-require-effective-target vect_early_break_hw } */
/* { dg-require-effective-target vect_int } */
/* { dg-additional-options "-O3 -fvect-cost-model=unlimited" } */

#include "tree-vect.h"

int a[64] __attribute__((aligned (64)));

__attribute__((noipa)) int
foo (void)
{
  int k = -__INT_MAX__;
  for (int i = 0; i < 4; ++i, k += __INT_MAX__ / 2)
    if (a[i])
      return k > 0;
  return 0;
}

int
main (void)
{
  check_vect ();
  for (int i = 0; i < 4; ++i)
    {
      a[i] = 1;
      if (foo () != (i == 3))
	__builtin_abort ();
      a[i] = 0;
    }
  return 0;
}

/* The third update is representable, although the accumulated offset from
   -INT_MAX is not.  There is no fourth update on any tested path.  */
/* { dg-final { scan-tree-dump "LOOP VECTORIZED" "vect" } } */
