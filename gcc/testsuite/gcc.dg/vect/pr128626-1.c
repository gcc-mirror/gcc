#include <stdlib.h>
#include "tree-vect.h"

int n = 4;
int main ()
{
  check_vect ();
  int *p = malloc(sizeof (int) * (4 + 1));
  for (int i = 0; i <= 4; i++)
    p[i] = i;
  unsigned s = 0;
  for (int k = 0; k < n; k++)
    {
      ((float *)p)[k] = 1;
      s += p[k + 1];
    }
  if (s != 10)
    abort ();
}
