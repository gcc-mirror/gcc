/* PR tree-optimization/128404 */
/* { dg-additional-options "-O3" } */
/* { dg-require-effective-target vect_int } */

#include "tree-vect.h"

#define N 64

signed char a[N];
unsigned int r[N];

/* The range of C is [0, 0] where A is used.  */

__attribute__ ((noipa)) void
f (unsigned int c)
{
  for (int i = 0; i < N; i++)
    r[i] = ((unsigned long long) c + (unsigned int) (c ? 0 : a[i])) / 2;
}

int
main (void)
{
  check_vect ();

#pragma GCC novector
  for (int i = 0; i < N; i++)
    a[i] = i - 32;
  f (0);
#pragma GCC novector
  for (int i = 0; i < N; i++)
    if (r[i] != (unsigned int) (i - 32) >> 1)
      __builtin_abort ();
  return 0;
}
