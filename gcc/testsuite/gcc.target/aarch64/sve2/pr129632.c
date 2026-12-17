/* PR target/129632 */
/* { dg-do run { target aarch64_sve2_hw } } */
/* { dg-options "-O2 -march=armv8.5-a+sve2" } */

#define N 64

__attribute__((noipa)) void
f (unsigned *restrict z, const unsigned *restrict x,
   const unsigned *restrict y, int n)
{
  for (int i = 0; i < n; i++)
    {
      unsigned xr = x[2 * i], xi = x[2 * i + 1];
      unsigned yr = y[2 * i], yi = y[2 * i + 1];
      z[2 * i] += xr * yr - xi * yi;
      z[2 * i + 1] += xr * yi + xi * yr;
    }
}

unsigned x[2 * N], y[2 * N], z[2 * N];

int
main (void)
{
  for (int i = 0; i < N; i++)
    {
      x[2 * i] = 1;
      x[2 * i + 1] = 4;
      y[2 * i] = 2;
      y[2 * i + 1] = 7;
      z[2 * i] = 1000;
      z[2 * i + 1] = 1001;
    }
  f (z, x, y, N);
  for (int i = 0; i < N; i++)
    if (z[2 * i] != 974 || z[2 * i + 1] != 1016)
      __builtin_abort ();
  return 0;
}
