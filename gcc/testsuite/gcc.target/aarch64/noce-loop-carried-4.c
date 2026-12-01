/* { dg-do compile } */
/* { dg-options "-O3 -mcpu=neoverse-v2 -fno-tree-vectorize" } */

/* POS is carried around the loop and updated by a single conditional add.
   The branch should be kept rather than putting a select on the recurrence
   of POS.  */

unsigned long
f (const unsigned char *eb, unsigned long pos, int n)
{
  for (int i = 0; i < n; i++)
    {
      unsigned e = eb[i];
      if (e & 1)
	pos += e;
    }
  return pos;
}

/* { dg-final { scan-assembler-not "\tcsel\t" } } */
/* { dg-final { scan-assembler "\ttbn?z\t" } } */
