/* { dg-do compile } */
/* { dg-options "-O3 -mcpu=neoverse-v2 -fno-tree-vectorize" } */

/* POS is carried around the loop, but only its own update uses it.  The
   select delays only the next update of POS and no other computation, so
   the cost limit decides and the update is if-converted.  The condition is
   0/2 rather than 0/1 so that phiopt does not fold the add first.  */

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
