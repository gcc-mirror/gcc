/* { dg-do run } */
/* { dg-options "-O3 -fno-vect-cost-model -march=armv8-a -fdump-tree-vect-details" } */

struct result { unsigned i; int prev; };
__attribute__((noipa)) struct result
f (const int *a, int needle)
{
  a = __builtin_assume_aligned (a, 16);
  int prev = -1;
  unsigned i;
  for (i = 0; i < 16; ++i)
    {
      int curr = a[i];
      if (curr == needle)
	break;
      prev = curr;
    }
  return (struct result) {i, prev};
}

int
main (void)
{
  const int a[16] __attribute__((aligned (16))) = {1, 2, 3, 4};
  struct result r = f (a, 3);
  if (r.i != 2 || r.prev != 2)
    __builtin_abort ();
  r = f (a, 1);
  if (r.i != 0 || r.prev != -1)
    __builtin_abort ();
  r = f (a, 9);
  if (r.i != 16 || r.prev != 0)
    __builtin_abort ();
  return 0;
}

/* { dg-final { scan-tree-dump "LOOP VECTORIZED" "vect" } } */
