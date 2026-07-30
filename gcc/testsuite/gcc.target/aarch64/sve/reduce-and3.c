/* { dg-do run } */
/* { dg-options "-O2 -ftree-vectorize -fdump-tree-slp2-details -fvect-cost-model=unlimited" } */

__attribute__ ((noipa)) int
reduce_and3 (const int *p)
{
  return p[0] & p[1] & p[2];
}

int
main (void)
{
  const int p[] = {7, 3, 5};

  if (reduce_and3 (p) != 1)
    __builtin_abort ();

  return 0;
}

/* { dg-final { scan-tree-dump "not vectorized: basic block reduction epilogue operation unsupported" "slp2" } } */
