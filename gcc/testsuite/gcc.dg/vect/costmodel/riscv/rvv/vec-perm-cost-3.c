/* { dg-do compile } */
/* { dg-options "-march=rva23u64 -mabi=lp64d -mtune=generic -O3 -mrvv-max-lmul=m4 -fdump-tree-vect-details" } */

void
f (int *restrict a, int *restrict b, int n)
{
  for (int i = 0; i < n; i++)
    {
      a[2 * i] = b[2 * i + 1] + 1;
      a[2 * i + 1] = b[2 * i] + 2;
    }
}

/* { dg-final { scan-tree-dump "optimized: loop vectorized" "vect" } } */
/* { dg-final { scan-tree-dump "load permutation \\{ 1 0 \\}" "vect" } } */
/* { dg-final { scan-tree-dump "vec_perm costs 16 in body" "vect" } } */
