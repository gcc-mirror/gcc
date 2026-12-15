/* { dg-do run } */
/* PR middle-end/129574 */

#define N 64

__attribute__((noinline)) void
f (int n, int *b)
{
#pragma omp target teams distribute parallel for simd map(from: b[0:n])
  for (int i = 0; i < n; i++)
    {
      char c[n];
      __builtin_memset (c, 'a' + i % 3, n);
      b[i] = c[(i * 7) % n] + n;
    }
}

int
main ()
{
  int b[N];
  f (N, b);
  for (int i = 0; i < N; i++)
    if (b[i] != 'a' + i % 3 + N)
      __builtin_abort ();
  return 0;
}
