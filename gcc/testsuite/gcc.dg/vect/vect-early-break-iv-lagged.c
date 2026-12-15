/* The epilogue must keep the identity of two IVs when the header value of
   one IV is also the latch value of the other.  */
/* { dg-do run } */
/* { dg-add-options vect_early_break } */
/* { dg-require-effective-target vect_early_break_hw } */
/* { dg-require-effective-target vect_int } */
/* { dg-additional-options "-O3 -fvect-cost-model=unlimited" } */

#include "tree-vect.h"

__attribute__ ((noipa)) int
find (const unsigned *data, unsigned n)
{
  unsigned x = 100, y = 101;
  for (unsigned i = 0; i < n; ++i)
    {
      if (data[i] == x + 3 * y)
	return 1;
      x = y;
      ++y;
    }
  return 0;
}

int
main (void)
{
  check_vect ();
  unsigned data[21] = { 0 };
  data[20] = 483;
  if (!find (data, 21))
    __builtin_abort ();
  return 0;
}

/* { dg-final { scan-tree-dump "LOOP VECTORIZED" "vect" { target aarch64*-*-* } } } */
