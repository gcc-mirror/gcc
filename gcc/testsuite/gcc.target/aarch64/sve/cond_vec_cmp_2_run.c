/* { dg-do run { target aarch64_sve_hw } } */
/* { dg-options "-O2 -ftree-vectorize -march=armv8-a+sve -msve-vector-bits=scalable --param=aarch64-autovec-preference=sve-only" } */

#define N 1024

void __attribute__ ((noipa))
f (int *__restrict a, int *__restrict b, int *__restrict c,
   int *__restrict d)
{
  for (int i = 0; i < N; ++i)
    if (c[i] != 0 && a[i] < b[i])
      d[i] = a[i];
}

int
main (void)
{
  int a[N], b[N], c[N], d[N];

  for (int i = 0; i < N; ++i)
    {
      a[i] = i % 31;
      b[i] = 15;
      c[i] = (i & 3) != 0;
      d[i] = -1;
    }

  f (a, b, c, d);

  for (int i = 0; i < N; ++i)
    {
      int expected = (c[i] != 0 && a[i] < b[i]) ? a[i] : -1;
      if (d[i] != expected)
	__builtin_abort ();
    }

  return 0;
}
