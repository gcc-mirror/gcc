/* { dg-do compile } */
/* { dg-options "-O3 -mcpu=neoverse-v2" } */

/* The extra bits are consumed only when EB is nonzero.  Making the update of
   POS unconditional would put a select on the loop-carried recurrence of POS
   on every iteration, so the branch should be kept.  */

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
	  v += (x << (pos & 31)) >> e;
	  pos += e;
	}
      out[i] = v;
    }
  return pos;
}

/* { dg-final { scan-assembler-not "\tcsel\t" } } */
/* { dg-final { scan-assembler "\tcbz\t" } } */
