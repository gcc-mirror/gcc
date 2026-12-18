/* { dg-do compile } */
/* { dg-options "-O2 -floop-interchange -fdump-tree-linterchange-details" } */

int a[8], b[100][8], c[100][8], d[100][8], e[100][8];

void
f (unsigned n)
{
  for (int i = 0; i < 8; i++)
    {
      int s = 0;
      unsigned j = n;
      do
	s += b[j - 1][i] * d[j - 1][i] + c[j - 1][i] * e[j - 1][i];
      while (--j != 0);
      a[i] = s;
    }
}

/* { dg-final { scan-tree-dump "is interchanged" "linterchange" } } */
