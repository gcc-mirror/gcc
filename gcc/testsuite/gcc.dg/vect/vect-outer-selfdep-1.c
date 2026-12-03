/* PR129256 */
/* { dg-require-effective-target vect_int } */

#include "tree-vect.h"

unsigned B[19];

void __attribute__((noipa))
f (unsigned *p, unsigned k)
{
  for (int i = 0; i < 8; i++)
    for (int j = 0; j < 12; j++)
      p[i + j] = k * i;
}

int
main (void)
{
  check_vect ();

  f (B, 1);
  /* The last store to p[n] comes from the largest i with i <= n
     and n - i < 12, so p[n] = min (n, 7).  */
  for (int n = 0; n < 19; n++)
    if (B[n] != (n < 7 ? n : 7))
      abort ();
  return 0;
}

/* { dg-final { scan-tree-dump-not "OUTER LOOP VECTORIZED" "vect" } } */
