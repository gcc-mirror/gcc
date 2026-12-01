/* { dg-do compile } */
/* { dg-options "-O3 -mcpu=neoverse-v2 -fno-tree-vectorize" } */

/* POS is reloaded from memory on every iteration, so it is not carried
   around the loop.  The conditional update is a loop-local temporary and
   should still be if-converted.  */

void
f (unsigned x, const unsigned char *eb, unsigned *out,
   const unsigned long *p0, unsigned long *p1, int n)
{
  for (int i = 0; i < n; i++)
    {
      unsigned e = eb[i];
      unsigned v = out[i];
      unsigned long pos = p0[i];
      if (e)
	{
	  v += (x << (pos & 31)) >> e;
	  pos += e;
	}
      out[i] = v;
      p1[i] = pos;
    }
}

/* { dg-final { scan-assembler "\tcsel\t" } } */
