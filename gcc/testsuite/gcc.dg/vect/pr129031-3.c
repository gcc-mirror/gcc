/* { dg-additional-options "-ftrapv" } */

#include "tree-vect.h"

#define N 64
signed char a[N], b[N];

__attribute__((noipa)) void
f (void)
{
  for (int i = 0; i < N; i++)
    {
      int n = -a[i];
      b[i] = (signed char) n == a[i];
    }
}

int
main (void)
{
  check_vect ();
  for (int i = 0; i < N; i++)
    a[i] = (i & 1) ? -128 : i;
  f ();
  for (int i = 0; i < N; i++)
    if (b[i] != ((i & 1) || i == 0))
      __builtin_abort ();
  return 0;
}
