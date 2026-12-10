/* { dg-do run } */
/* { dg-options "-O3 -ffast-math -fno-vect-cost-model -march=armv8-a -fdump-tree-vect-details" } */

struct result { unsigned i; float k; int y; };
__attribute__((noipa)) struct result
f (const int *a, float k)
{
  a = __builtin_assume_aligned (a, 16);
  int y = 0;
  unsigned i;
  for (i = 0; i < 16; ++i, k += 256.0f)
    {
      y = (int) (unsigned) k;
      if (a[i] == y)
	break;
    }
  return (struct result) {i, k, y};
}

int
main (void)
{
  const int a[16] __attribute__((aligned (16))) = {(-2147483647 - 1)};
  struct result r = f (a, 2147483648.0f);
  if (r.i != 0 || r.k != 2147483648.0f || r.y != (-2147483647 - 1))
    __builtin_abort ();
  return 0;
}

/* { dg-final { scan-tree-dump "LOOP VECTORIZED" "vect" } } */
