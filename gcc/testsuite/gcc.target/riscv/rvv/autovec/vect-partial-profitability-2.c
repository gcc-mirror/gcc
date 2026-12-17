/* { dg-do compile } */
/* { dg-options "-O3 -march=rv64gcv -mabi=lp64d --param=min-vect-loop-bound=4 -fdump-tree-vect-details" } */

/* Verify that both the bounded early-exit loop and the uncounted loop
   remain vectorized.  */

int
eb_find (const int * __restrict a, int n, int target)
{
  for (int i = 0; i < n; ++i)
    if (a[i] == target)
      return i;
  return -1;
}

int
uncounted_find (const int *a, int target)
{
  int i = 0;
  while (a[i] != target)
    i++;
  return i;
}

/* { dg-final { scan-tree-dump "Loop being analyzed as uncounted" "vect" } } */
/* { dg-final { scan-tree-dump-times "LOOP VECTORIZED" 2 "vect" } } */
