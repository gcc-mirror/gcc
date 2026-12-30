/* PR tree-optimization/128404 */
/* { dg-require-effective-target vect_int } */

#include "tree-vect.h"

#define N 64

signed char a[N], b[N];
short c[N], d[N];
int r1[N], r2[N];
long long r3[N];
unsigned short r4[N];

__attribute__ ((noipa)) void
f1 (int n)
{
  for (int i = 0; i < n; i++)
    {
      unsigned short p = a[i] + b[i];
      int x = p;
      r1[i] = x >> 1;
    }
}

__attribute__ ((noipa)) void
f2 (int n)
{
  for (int i = 0; i < n; i++)
    {
      unsigned short p = a[i] + b[i] + 1;
      int x = p;
      r2[i] = x >> 1;
    }
}

__attribute__ ((noipa)) void
f3 (int n)
{
  for (int i = 0; i < n; i++)
    {
      unsigned int p = c[i] + d[i];
      long long x = p;
      r3[i] = x >> 1;
    }
}

/* The users need exactly the precision of the shift.  */
__attribute__ ((noipa)) void
f4 (int n)
{
  for (int i = 0; i < n; i++)
    {
      unsigned short p = a[i] + b[i];
      int x = p;
      r4[i] = x >> 1;
    }
}

int
main (void)
{
  check_vect ();

#pragma GCC novector
  for (int i = 0; i < N; i++)
    {
      a[i] = b[i] = -2;
      c[i] = d[i] = -1;
    }
  f1 (N);
  f2 (N);
  f3 (N);
  f4 (N);
#pragma GCC novector
  for (int i = 0; i < N; i++)
    if (r1[i] != 32766 || r2[i] != 32766 || r3[i] != 2147483647
	|| r4[i] != 32766)
      __builtin_abort ();
  return 0;
}
