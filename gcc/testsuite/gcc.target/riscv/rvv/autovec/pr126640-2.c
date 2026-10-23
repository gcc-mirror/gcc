/* { dg-do compile } */
/* { dg-options "-march=rv64gcv -mabi=lp64d -O3 -mcpu=sifive-p870-d -fdump-tree-vect-details" } */

/* -mcpu allows misaligned vector accesses.  */

typedef int __attribute__ ((aligned (1))) uint_u;

void
f (uint_u *a, uint_u *b, int n)
{
  for (int i = 0; i < n; i++)
    a[i] = b[i] + 1;
}

/* { dg-final { scan-tree-dump "Vectorizing an unaligned access" "vect" } } */
/* { dg-final { scan-tree-dump-not "Versioning for alignment will be applied" "vect" } } */
