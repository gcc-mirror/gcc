/* { dg-do compile } */
/* { dg-options "-O3 -mcpu=neoverse-v2 -fno-tree-vectorize" } */

/* SUM is carried around the inner loop and only its own update uses it
   there.  The outer loop uses SUM after the inner loop ends, which does not
   delay the inner loop, so the update is if-converted.  */

void
f (const unsigned char *eb, unsigned long *out, int n, int m)
{
  for (int j = 0; j < m; j++)
    {
      unsigned long sum = 0;
      for (int i = 0; i < n; i++)
	{
	  unsigned e = eb[j * n + i];
	  if (e & 1)
	    sum += e;
	}
      out[j] = sum;
    }
}

/* { dg-final { scan-assembler "\tcsel\t" } } */
