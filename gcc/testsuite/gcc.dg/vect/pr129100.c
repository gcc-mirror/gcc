/* PR tree-optimization/129100 */

#include "tree-vect.h"

unsigned char b[512];

__attribute__((noipa)) void
f (unsigned char *a, unsigned char lo, unsigned char hi)
{
  unsigned char i = lo;
  do
    a[i++] = 1;
  while (i != hi);
}

int
main (void)
{
  check_vect ();

  f (b, 200, 200);              /* 256 iterations, i wraps from 255 to 0 */
  for (int j = 256; j < 512; j++)
    if (b[j] != 0)
      __builtin_abort ();
  return 0;
}
