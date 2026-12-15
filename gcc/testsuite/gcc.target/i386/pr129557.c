/* PR tree-optimization/129557 */
/* { dg-do compile } */
/* { dg-options "-O3 -mavx2 -mavx512fp16 -mavx512vl -mno-avx512dq -fdump-tree-vect-details" } */
/* { dg-final { scan-tree-dump-times "vectorized \[1-3] loops" 2 "vect" } } */

void
f1 (float *restrict p, unsigned long long *restrict q, int n)
{
  for (int i = 0; i < n; i++)
    p[i] = q[i] | 2;
}

void
f2 (float *restrict p, unsigned long long *restrict q, int n)
{
  for (int i = 0; i < n; i++)
    p[i] = q[i] & 0x7fffffff;
}

void
f3 (_Float16 *restrict p, unsigned long long *restrict q, int n)
{
  for (int i = 0; i < n; i++)
    p[i] = q[i] | 2;
}

void
f4 (_Float16 *restrict p, unsigned long long *restrict q, int n)
{
  for (int i = 0; i < n; i++)
    p[i] = q[i] & 0x7fff;
}
