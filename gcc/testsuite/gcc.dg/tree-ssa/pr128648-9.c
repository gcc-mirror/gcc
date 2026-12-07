/* PR tree-optimization/128648 */
/* { dg-do run } */
/* { dg-options "-O2 -floop-interchange -fno-move-loop-stores" } */

#define N 12

int A[N * N + N], B[N][N][N][N], C[N][N][N][N];

void __attribute__((noipa))
f (int m)
{
  for (int i = 0; i < N; i++)
    for (int l = 0; l < N; l++)
      for (int j = 0; j < N; j++)
	{
	  int s = 0;
	  for (int k = 0; k < N; k++)
	    s += (B[i][l][k][j] * C[i][l][k][j] + (B[i][l][k][j] ^ C[i][l][k][j])
		  + B[i][l][k][j] * B[i][l][k][j]);
	  A[i * m + l] = s;
	}
}

int
main (void)
{
  for (int a = 0; a < N; a++)
    for (int b = 0; b < N; b++)
      for (int c = 0; c < N; c++)
	for (int d = 0; d < N; d++)
	  {
	    B[a][b][c][d] = a + 3 * b + 7 * c + 11 * d;
	    C[a][b][c][d] = a - b + c - d;
	  }
  f (N);
  for (int i = 0; i < N; i++)
    for (int l = 0; l < N; l++)
      {
	int s = 0;
	for (int k = 0; k < N; k++)
	  {
	    int b = i + 3 * l + 7 * k + 11 * (N - 1), c = i - l + k - (N - 1);
	    s += b * c + (b ^ c) + b * b;
	  }
	if (A[i * N + l] != s)
	  __builtin_abort ();
      }
  return 0;
}
