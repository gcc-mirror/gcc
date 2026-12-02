/* PR tree-optimization/129241 */
/* { dg-do run } */
/* { dg-add-options vect_early_break } */
/* { dg-require-effective-target vect_early_break_hw } */
/* { dg-require-effective-target vect_int } */
/* { dg-additional-options "-O3" } */

#include "tree-vect.h"

int
main (void)
{
  check_vect ();

  int xs[4] = { 0, 8, 4, 3 };
  int *p = xs;
  int *q = xs + 3;

  while (p != q)
    if (*p++ & 3)
      __builtin_abort ();

  return 0;
}

/* { dg-final { scan-tree-dump "LOOP VECTORIZED" "vect" { target aarch64*-*-* } } } */
