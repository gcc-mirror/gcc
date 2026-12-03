/* { dg-do compile { target lp64 } } */
/* { dg-additional-options "-O3 -fno-tree-vectorize" } */

/* The evolution steps of the self-dependence of the first store do not
   fit a signed HOST_WIDE_INT distance computation; this used to ICE
   in add_multivariate_self_dist.  */

void
f (unsigned *p, unsigned *q, unsigned k, int n)
{
  for (int i = 0; i < 8; i++)
    for (int j = 0; j < n; j++)
      {
	p[i + (unsigned long) j * (1UL << 61)] = k * i;
	q[i + j] = k;
      }
}
