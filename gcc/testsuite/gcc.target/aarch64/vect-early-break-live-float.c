/* { dg-do run } */
/* { dg-options "-O3 -fno-trapping-math -fno-vect-cost-model -march=armv8-a -fdump-tree-vect-details" } */

__attribute__((noipa)) float
f (const float *a, float key)
{
  a = __builtin_assume_aligned (a, 16);
  float last = 0;
  for (unsigned i = 0; i < 16; ++i)
    {
      last = a[i] + 1;
      if (last > key)
	break;
    }
  return last;
}

int
main (void)
{
  const float a[16] __attribute__((aligned (16))) = {1, 2};
  if (f (a, 1.5f) != 2 || f (a, 2.5f) != 3 || f (a, 9) != 1)
    __builtin_abort ();
  return 0;
}

/* { dg-final { scan-tree-dump "LOOP VECTORIZED" "vect" } } */
