/* { dg-do run { target aarch64_sve_hw } } */
/* { dg-options "-O3 -fno-trapping-math -fno-vect-cost-model -march=armv8-a+sve -mautovec-preference=sve-only" } */

/* Inverting the comparison can set unused bits between the .s predicate
   elements.  Those bits must not end the prefix used to count iterations.  */
__attribute__((noipa)) unsigned
f (const float *a, float key, unsigned base)
{
  a = __builtin_assume_aligned (a, 16);
  for (unsigned i = 0; i < 16; ++i, base += 3)
    if (!(a[i] <= key))
      break;
  return base;
}

int
main (void)
{
  const float a[16] __attribute__((aligned (16))) = {1, 2, 3, 4, 5, 6};
  if (f (a, 2, 10) != 16 || f (a, 4, 10) != 22 || f (a, 99, 10) != 58)
    __builtin_abort ();
  return 0;
}
