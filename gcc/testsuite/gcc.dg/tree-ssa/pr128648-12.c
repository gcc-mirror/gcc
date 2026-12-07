/* PR tree-optimization/128648 */
/* { dg-do compile } */
/* { dg-options "-O2 -floop-interchange -fdump-tree-linterchange-details" } */

#define N 16

int A[N * N + 2 * N], B[N][N][N];

void
f (int m)
{
  for (int i = 0; i < N; i++)
    for (int j = 0; j < N; j++)
      for (int k = 0; k < N; k++)
	A[m * i + 2 * k] = B[k][j][i] + i + j;
}

/* { dg-final { scan-tree-dump-times "is interchanged" 1 "linterchange" } } */
