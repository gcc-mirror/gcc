/* { dg-do compile } */
/* { dg-options "-O3 -mcpu=neoverse-v2" } */

/* As noce-loop-carried-1.c, but the arm updates POS before it uses POS to
   compute V.  V is computed from POS and stored after the arm, so the
   branch should be kept rather than putting a select on the recurrence of
   POS.  */

unsigned long
f (unsigned x, const unsigned char *eb, unsigned *out,
   unsigned long pos, int n)
{
  for (int i = 0; i < n; i++)
    {
      unsigned e = eb[i];
      unsigned v = out[i];
      if (e)
	{
	  pos += e;
	  v += (x << (pos & 31)) >> e;
	}
      out[i] = v;
    }
  return pos;
}

/* { dg-final { scan-assembler-not "\tcsel\t" } } */
/* { dg-final { scan-assembler "\tcbz\t" } } */
