/* The statement immediately before a doacross(sink: omp_cur_iteration - 1)
   construct in a loop nest with ordered(N) > collapse(M) must be executed
   in every iteration, not only in the first iteration of the inner loops.  */

extern void abort (void);

#define N 8
int a[N][N], c[N][N];
int d[N][N][N], e[N][N][N];

__attribute__((noipa)) void
foo (int n)
{
  int i, j;
  #pragma omp for ordered(2)
  for (i = 0; i < n; i++)
    for (j = 0; j < n; j++)
      {
	c[i][j] = i * n + j + 1;
	#pragma omp ordered doacross(sink: omp_cur_iteration - 1)
	a[i][j] = c[i][j];
	#pragma omp ordered doacross(source: omp_cur_iteration)
      }
}

__attribute__((noipa)) void
bar (int n)
{
  int i, j, k;
  #pragma omp for collapse(2) ordered(3)
  for (i = 0; i < n; i++)
    for (j = 0; j < n; j++)
      for (k = 0; k < n; k++)
	{
	  e[i][j][k] = (i * n + j) * n + k + 1;
	  #pragma omp ordered doacross(sink: omp_cur_iteration - 1)
	  d[i][j][k] = e[i][j][k];
	  #pragma omp ordered doacross(source: omp_cur_iteration)
	}
}

int
main ()
{
  int i, j, k;
  #pragma omp parallel num_threads(4)
  {
    foo (N);
    bar (N);
  }
  for (i = 0; i < N; i++)
    for (j = 0; j < N; j++)
      {
	if (a[i][j] != i * N + j + 1 || c[i][j] != i * N + j + 1)
	  abort ();
	for (k = 0; k < N; k++)
	  if (d[i][j][k] != (i * N + j) * N + k + 1
	      || e[i][j][k] != (i * N + j) * N + k + 1)
	    abort ();
      }
  return 0;
}
