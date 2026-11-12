/* PR tree-optimization/128639 */
/* The division by zero traps only on targets where integer division traps,
   elsewhere the test passes with or without the fix.  */
/* { dg-do run } */

#include <stdlib.h>

int z;

__attribute__((noipa)) int
f (int n, int d)
{
  if (!n)
    {
      if (!d)
	exit (0);
      return 0;
    }
  int r = f (n - 1, d);
  return r + 2 / d;
}

int
main (void)
{
  f (1, z);
  abort ();
}
