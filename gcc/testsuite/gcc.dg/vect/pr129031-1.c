#include "tree-vect.h"

signed char a[64], b[64];

int
main (void)
{
  check_vect ();
  for (int f = 0; f < 64; f++)
    a[f] = -128;
  for (int f = 0; f < 64; f++)
    b[f] = (signed char) (a[f] / -1) <= 0;
  if (b[0] != 1)
    __builtin_abort ();
  return 0;
}
