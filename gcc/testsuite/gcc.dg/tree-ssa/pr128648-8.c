/* PR tree-optimization/128648 */
/* { dg-do run } */
/* { dg-options "-O2 -floop-interchange -fno-move-loop-stores" } */

#define N 12

int A[N], D[N][N], B[N][N][N][N], C[N][N][N][N];

void __attribute__((noipa))
f (void)
{
  for (int i = 0; i < N; i++)
    for (int j = 0; j < N; j++)
      {
	int s = 0;
	for (int k = 0; k < N; k++)
	  s += (B[0][k][i][j] * C[0][k][i][j] + (B[0][k][i][j] ^ C[0][k][i][j])
		+ B[0][k][i][j] * B[0][k][i][j]);
	A[i] = s;
      }
}

void __attribute__((noipa))
g (void)
{
  for (int i = 0; i < N; i++)
    for (int l = 0; l < N; l++)
      for (int j = 0; j < N; j++)
	{
	  int s = 0;
	  for (int k = 0; k < N; k++)
	    s += (B[i][k][l][j] * C[i][k][l][j] + (B[i][k][l][j] ^ C[i][k][l][j])
		  + B[i][k][l][j] * B[i][k][l][j]);
	  D[i][j] = s;
	}
}

static int
h (int b, int c)
{
  return b * c + (b ^ c) + b * b;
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
  f ();
  g ();
  for (int i = 0; i < N; i++)
    {
      int s = 0;
      for (int k = 0; k < N; k++)
	s += h (3 * k + 7 * i + 11 * (N - 1), i - k - (N - 1));
      if (A[i] != s)
	__builtin_abort ();
      for (int j = 0; j < N; j++)
	{
	  s = 0;
	  for (int k = 0; k < N; k++)
	    s += h (i + 3 * k + 7 * (N - 1) + 11 * j, i - k + N - 1 - j);
	  if (D[i][j] != s)
	    __builtin_abort ();
	}
    }
  return 0;
}
