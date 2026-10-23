/* { dg-do compile } */
/* { dg-options "-march=rv64gcv -mabi=lp64d -O3 -mcpu=sifive-p870-d -mvector-strict-align -fdump-tree-vect-details" } */

/* -mvector-strict-align overrides -mcpu.  */

typedef int __attribute__ ((aligned (1))) uint_u;

void
f (uint_u *a, uint_u *b, int n)
{
  for (int i = 0; i < n; i++)
    a[i] = b[i] + 1;
}

/* { dg-final { scan-tree-dump "Versioning for alignment will be applied" "vect" } } */
/* { dg-final { scan-tree-dump-not "Vectorizing an unaligned access" "vect" } } */
