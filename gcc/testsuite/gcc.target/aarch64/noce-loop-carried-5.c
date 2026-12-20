/* { dg-do compile } */
/* { dg-options "-O3 -mcpu=neoverse-v2 -fno-tree-vectorize --param max-rtl-if-conversion-unpredictable-cost=100" } */

/* An explicit cost limit applies even when the update of POS is carried
   around the loop.  The condition is 0/2, which phiopt leaves alone, so
   the update reaches RTL if-conversion and the explicit cost limit
   if-converts it to a csel.  */

unsigned long
f (const unsigned char *eb, unsigned long pos, int n)
{
  for (int i = 0; i < n; i++)
    {
      unsigned e = eb[i];
      if (e & 2)
	pos += e;
    }
  return pos;
}

/* { dg-final { scan-assembler "\tcsel\t" } } */
