#include <stdlib.h>
#include "tree-vect.h"

int c;

__attribute__((noinline))
void foo (void *buf)
{
  int (*p)[10] = (int (*)[10])buf;
  float (*q)[10] = (float (*)[10])buf;
  short b;
  for (b = 0; b < 4; b++)
    for (c = 0; c <= 6; c++)
      {
        int val = p[c][b + 2];
        q[c + 1][b + 1] = (float)val;
      }
}

int main ()
{
  check_vect ();

  void *buf = malloc (sizeof (int) * 100);
  int *p = (int *)buf;
  float *q = (float *)buf;
  for (int i = 0; i < 100; i++)
    p[i] = i;

  foo (buf);

  short b;
#pragma GCC novector
  for (b = 0; b < 4; b++)
    for (c = 0; c <= 6; c++)
      if (q[(c + 1) * 10 + b + 1] != (float)(c * 10 + b + 2))
	abort ();

  free (buf);
  return 0;
}
