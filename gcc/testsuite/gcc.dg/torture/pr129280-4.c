/* { dg-do run } */
/* { dg-require-effective-target int32plus } */
/* { dg-additional-options "-floop-interchange" } */

#define M 64
int a[M][M], b[M][M], c[M][M], d[M][M], r[M][M];

__attribute__((noipa)) void
f (int n)
{
  for (int j = 0; j < n; j++)
    for (int k = 0; k < n; k++)
      {
	int s = 0;
	for (int i = 0; i < n; i++)
	  s += a[i][k] * b[i][j] + c[i][k] * d[i][j] + (a[i][k] ^ c[i][k]);
	r[j][k] = s;
      }
}

int
main ()
{
  for (int i = 0; i < M; i++)
    for (int j = 0; j < M; j++)
      {
	a[i][j] = i;
	b[i][j] = j;
	c[i][j] = 1;
	d[i][j] = 1;
      }
  f (M);
  for (int j = 0; j < M; j++)
    for (int k = 0; k < M; k++)
      if (r[j][k] != (j + 1) * (M * (M - 1) / 2) + M)
	__builtin_abort ();
  return 0;
}
