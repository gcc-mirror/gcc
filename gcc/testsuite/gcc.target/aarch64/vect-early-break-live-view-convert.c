/* { dg-do run } */
/* { dg-options "-O3 -fno-vect-cost-model -march=armv8-a -fdump-tree-vect-details" } */

union bits { unsigned i; float f; };
struct result { unsigned i; float value; };
__attribute__((noipa)) struct result
f (const float *a, unsigned k)
{
  a = __builtin_assume_aligned (a, 16);
  unsigned i;
  float value = 0;
  for (i = 0; i < 16; ++i, ++k)
    {
      value = ((union bits) { .i = k }).f;
      if (a[i] == value)
	break;
    }
  return (struct result) {i, value};
}

int
main (void)
{
  const float a[16] __attribute__((aligned (16))) = {1.0f};
  struct result r = f (a, 0x3f800000);
  if (r.i != 0 || r.value != 1.0f)
    __builtin_abort ();
  return 0;
}

/* { dg-final { scan-tree-dump "LOOP VECTORIZED" "vect" } } */
