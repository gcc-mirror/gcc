/* { dg-do compile } */
/* { dg-options "-march=rva23u64 -mabi=lp64d -mtune=generic -O3 -mrvv-max-lmul=m4 -fdump-tree-vect-details" } */

void
f (int *restrict a, int *restrict b, int n)
{
  for (int i = 0; i < n; i++)
    a[i] = b[n - i - 1] + 1;
}

/* { dg-final { scan-tree-dump "optimized: loop vectorized" "vect" } } */
/* { dg-final { scan-tree-dump "vec_perm costs 16 in body" "vect" } } */
