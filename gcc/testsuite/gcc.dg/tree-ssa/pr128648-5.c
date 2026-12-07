/* PR tree-optimization/128648 */
/* { dg-do run } */
/* { dg-options "-O2 -floop-interchange" } */

#define N 8

int A[5 * N], B[N][N][N];

void __attribute__((noipa))
f (void)
{
  for (int i = 0; i < N; i++)
    for (int j = 0; j < N; j++)
      {
	int sum = 0;
	for (int k = 0; k < N; k++)
	  sum += B[j][i][k];
	A[i + 4 * j] = sum;
      }
}

int
main (void)
{
  for (int j = 0; j < N; j++)
    for (int i = 0; i < N; i++)
      for (int k = 0; k < N; k++)
	B[j][i][k] = 100 * i + j;
  f ();
  /* The last store to A[x] comes from the largest i with i <= x,
     x - i a multiple of 4 and (x - i) / 4 < N.  */
  for (int x = 0; x < 4 * (N - 1) + N; x++)
    {
      int i = x < N - 1 ? x : N - 1;
      while ((x - i) % 4 != 0 || (x - i) / 4 >= N)
	i--;
      if (A[x] != N * (100 * i + (x - i) / 4))
	__builtin_abort ();
    }
  return 0;
}
