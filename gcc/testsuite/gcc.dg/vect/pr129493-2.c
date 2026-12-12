/* PR tree-optimization/129493 */
/* Keep the invariant widening multiplication inside the loop.  */
/* { dg-additional-options "-fno-tree-loop-im -fno-tree-scev-cprop -fno-tree-pre" } */

#include "tree-vect.h"

__attribute__((noipa)) long long
f (unsigned b, unsigned k, int n)
{
  long long j = 0;
  for (int i = 0; i < n; i++)
    j += (long long) b * k;
  return j;
}

int
main (void)
{
  check_vect ();

  if (f (3, 5, 21) != 3 * 5 * 21)
    __builtin_abort ();

  return 0;
}
