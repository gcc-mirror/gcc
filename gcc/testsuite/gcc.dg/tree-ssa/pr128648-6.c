/* PR tree-optimization/128648 */
/* { dg-do run } */
/* { dg-options "-O2 -floop-interchange -fno-move-loop-stores -fdump-tree-linterchange-details" } */

#define N 64

int A[1], B[N][N], C[N][N];

void __attribute__((noipa))
f (void)
{
  for (int i = 0; i < N; i++)
    {
      int sum = 0;
      for (int j = 0; j < N; j++)
	sum += B[j][i] * C[j][i] + (B[j][i] ^ C[j][i]) + B[j][i] * B[j][i];
      A[0] = sum;
    }
}

int
main (void)
{
  for (int j = 0; j < N; j++)
    for (int i = 0; i < N; i++)
      {
	B[j][i] = i + 2 * j;
	C[j][i] = i - j;
      }
  f ();
  int sum = 0;
  for (int j = 0; j < N; j++)
    {
      int b = N - 1 + 2 * j, c = N - 1 - j;
      sum += b * c + (b ^ c) + b * b;
    }
  if (A[0] != sum)
    __builtin_abort ();
  return 0;
}

/* { dg-final { scan-tree-dump-not "Loop_pair<outer:., inner:.> is interchanged" "linterchange" } } */
