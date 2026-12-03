/* { dg-do compile } */
/* { dg-require-effective-target vect_int } */
/* { dg-require-effective-target lp64 } */
/* { dg-additional-options "-fdump-tree-vect-details" } */

/* The self-dependence distance of the inner loop store is
   (1 << 32) + 1 which does not fit an int; make sure it is not
   truncated to 1 which would prevent outer loop vectorization.  */

void
f (unsigned *p, unsigned k)
{
  for (int i = 0; i < 8; i++)
    for (int j = 0; j < 12; j++)
      p[i + (long) j * ((1L << 32) + 1)] = k * i;
}

/* { dg-final { scan-tree-dump "OUTER LOOP VECTORIZED" "vect" } } */
