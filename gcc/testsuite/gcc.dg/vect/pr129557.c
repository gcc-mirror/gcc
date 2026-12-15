/* PR tree-optimization/129557 */

#include "tree-vect.h"

static unsigned long long in[5] = { 0xfffffffffffffffeULL, 2, 3, 4, 5 };

__attribute__((noipa)) void
f (float *p, unsigned long long *q, int n)
{
  for (int i = 0; i < n; i++)
    p[i] = q[i] | 2;
}

int
main (void)
{
  float a[8];
  float *p = a;
  static unsigned long long b[8] = { 0x8000000000000000ULL,
				     0xfffffffffffffffcULL,
				     0, 1, 0x7fffffffULL, 5, 6, 7 };

  check_vect ();

  for (int i = 0; i < 5; i++)
    p[i] = in[i];
  if (a[0] != 0x1p64f)
    __builtin_abort ();

  f (a, b, 8);
  if (a[0] != 0x1p63f || a[1] != 0x1p64f || a[2] != 2 || a[3] != 3
      || a[4] != 0x1p31f)
    __builtin_abort ();
  return 0;
}
