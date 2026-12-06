#include "tree-vect.h"

#define N 64
int a[N];
signed char r[N], r2[N];

__attribute__((noipa)) void
f (void)
{
  for (int i = 0; i < N; i++)
    {
      int n = -a[i];
      r[i] = n;
      r2[i] = (signed char) n > 0;
    }
}

int
main (void)
{
  check_vect ();
  for (int i = 0; i < N; i++)
    a[i] = (i & 1) ? -128 : 128;
  f ();
  for (int i = 0; i < N; i++)
    if (r2[i] != 0)
      __builtin_abort ();
  return 0;
}
