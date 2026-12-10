/* { dg-do run { target aarch64_sve128_hw } } */
/* { dg-options "-O3 -fno-vect-cost-model -march=armv8-a+sve -msve-vector-bits=128 -mautovec-preference=sve-only --param=vect-partial-vector-usage=2" } */

/* Grouped live IVs still need ordinary extraction when stores require a
   scalar early-exit epilogue.  Do not use unsupported partial vectors.  */
struct result { unsigned i; int x, y; };

__attribute__((noipa)) struct result
f (const int *restrict a, int *restrict out, unsigned n)
{
  a = __builtin_assume_aligned (a, 16);
  out = __builtin_assume_aligned (out, 16);
  int x = 1, y = 2;
  unsigned i;
  for (i = 0; i < n; ++i)
    {
      if (a[i] == 42)
	break;

      out[2 * i] = x;
      out[2 * i + 1] = y;
      x += 2;
      y += 2;
    }
  return (struct result) {i, x, y};
}

int
main (void)
{
  const int a[8] __attribute__((aligned (16))) = {0, 0, 42};
  int out[16] __attribute__((aligned (16))) = {0};
  const int expected[16] = {1, 2, 3, 4};
  struct result r = f (a, out, 7);
  if (r.i != 2 || r.x != 5 || r.y != 6
      || __builtin_memcmp (out, expected, sizeof out) != 0)
    __builtin_abort ();
  return 0;
}
