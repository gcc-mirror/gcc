/* { dg-do run { target aarch64_sve_hw } } */
/* { dg-options "-O3 -ffast-math -fno-vect-cost-model -march=armv8-a+sve -mautovec-preference=sve-only -mstrict-align -fdump-tree-vect-details" } */

__attribute__((noipa)) float
f (const float *a, unsigned n, float key, float k)
{
  a = __builtin_assume_aligned (a, 32, 4);
  for (unsigned i = 0; i < n; ++i, k += 3.0f)
    if (a[i] == key)
      break;
  return k;
}

int
main (void)
{
  const float a[20] __attribute__((aligned (32))) = {0, 7, 8};
  if (f (a + 1, 16, 7, 10) != 10 || f (a + 1, 16, 8, 10) != 13
      || f (a + 1, 16, 99, 10) != 58)
    __builtin_abort ();
  return 0;
}

/* { dg-final { scan-tree-dump "LOOP VECTORIZED" "vect" } } */
