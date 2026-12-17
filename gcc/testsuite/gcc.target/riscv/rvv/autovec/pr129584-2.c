/* PR tree-optimization/129584 */
/* { dg-do compile } */
/* { dg-options "-O3 -march=rv64gcv_zvfh_zvl256b -mabi=lp64d -mrvv-vector-bits=zvl -mrvv-max-lmul=m4 --param=vect-partial-vector-usage=0 -fdump-tree-vect-details" } */

void
foo (_Float16 *buf)
{
  for (unsigned long i = 0, j = 100; i < 100; i++, j--)
    buf[i] = j;
}

/* { dg-final { scan-tree-dump "epilogue loop vectorized" "vect" } } */
