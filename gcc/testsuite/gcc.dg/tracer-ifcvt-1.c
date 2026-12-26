/* { dg-do compile { target i?86-*-* x86_64-*-* aarch64*-*-* } } */
/* { dg-options "-O2 -ftracer -fdump-tree-tracer" } */

/* Ensure pass_tracer does not tail-duplicate across a small pure-arithmetic
   IF-THEN-JOIN diamond that RTL if-conversion can turn into conditional
   moves.  */

unsigned int
foo (unsigned int *a, unsigned int *b, unsigned int n, unsigned int q)
{
  unsigned int s = 0;
  for (unsigned int i = 0; i < n; i++)
    {
      unsigned int x = a[i];
      unsigned int y = b[i];
      if (x >= q)
	{
	  x -= q;
	  y += 1;
	}
      s += x ^ y;
    }
  return s;
}

/* { dg-final { scan-tree-dump "Skipping duplication of .* \\(ifcvt diamond\\)" "tracer" } } */
