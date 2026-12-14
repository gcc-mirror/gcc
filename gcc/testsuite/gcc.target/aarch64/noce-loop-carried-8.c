/* { dg-do compile } */
/* { dg-options "-O3 -mcpu=neoverse-v2 -fno-tree-vectorize" } */

/* Two conditional updates of SUM.  Only the updates of SUM use SUM, so
   both are if-converted, whichever is converted first.  */

unsigned long
f (const unsigned char *a, const unsigned char *b, int n)
{
  unsigned long sum = 0;
  for (int i = 0; i < n; i++)
    {
      unsigned x = a[i];
      unsigned y = b[i];
      if (x & 1)
	sum += x;
      if (y & 2)
	sum += y;
    }
  return sum;
}

/* { dg-final { scan-assembler-times "\tcsel\t" 2 } } */
