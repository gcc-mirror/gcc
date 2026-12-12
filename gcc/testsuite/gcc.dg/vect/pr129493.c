/* PR tree-optimization/129493 */

#include "tree-vect.h"

long a;
unsigned c;

__attribute__((noipa)) long
f (unsigned b)
{
  long j = c;
  unsigned e = c % 8 + 1;
  for (unsigned k = 0; k < 2; k++)
    for (unsigned g = b; g--;)
      for (unsigned h = 0; h < b; h++)
	for (unsigned i = 0; i < e; i++)
	  {
	    j = j + a;
	    if (k)
	      j = j + b;
	  }
  return j;
}

int
main (void)
{
  check_vect ();

  if (f (21) != 21 * 21 * 21)
    __builtin_abort ();

  return 0;
}
