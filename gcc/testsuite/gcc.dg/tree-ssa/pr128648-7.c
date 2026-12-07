/* PR tree-optimization/128648 */
/* { dg-do run } */
/* { dg-options "-O2 -floop-interchange" } */

#define N 32

int A[N], B[N][N][N], C[N][N][N];

void __attribute__((noipa))
f (void)
{
  for (int i = 0; i < N; i++)
    for (int j = 0; j < N; j++)
      {
	int s = 0;
	for (int k = 0; k < N; k++)
	  s += (B[k][j][i] * C[k][j][i] + (B[k][j][i] ^ C[k][j][i])
		+ B[k][j][i] * B[k][j][i]);
	A[j] = s;
      }
}

int
main (void)
{
  for (int k = 0; k < N; k++)
    for (int j = 0; j < N; j++)
      for (int i = 0; i < N; i++)
	{
	  B[k][j][i] = i + 3 * j + 7 * k;
	  C[k][j][i] = i - j + k;
	}
  f ();
  for (int j = 0; j < N; j++)
    {
      int s = 0;
      for (int k = 0; k < N; k++)
	{
	  int b = N - 1 + 3 * j + 7 * k, c = N - 1 - j + k;
	  s += b * c + (b ^ c) + b * b;
	}
      if (A[j] != s)
	__builtin_abort ();
    }
  return 0;
}
