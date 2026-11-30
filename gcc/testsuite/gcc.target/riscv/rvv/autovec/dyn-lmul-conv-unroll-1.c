/* { dg-do compile } */
/* { dg-options "-O3 -ffast-math -march=rv64gcv -mabi=lp64d -mrvv-max-lmul=conv-dynamic -fdump-tree-vect-details" } */

float
foo (const float *a, const float *b, int n)
{
  float s = 0.0f;
  #pragma GCC unroll 16
  for (int i = 0; i < n; i++)
    s += a[i] * b[i];
  return s;
}

/* { dg-final { scan-tree-dump-not "unexpected spills" "vect" } } */
/* { dg-final { scan-assembler ",m1," } } */
/* { dg-final { scan-assembler-not {,m[248],} } } */
