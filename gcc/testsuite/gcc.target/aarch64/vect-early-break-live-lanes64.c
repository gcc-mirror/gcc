/* { dg-do run } */
/* { dg-options "-O3 -fno-vect-cost-model -march=armv8-a -fdump-tree-vect-details" } */

__attribute__((noipa)) unsigned long long
f (const unsigned long long *a, unsigned long long needle)
{
  a = __builtin_assume_aligned (a, 16);
  unsigned long long last = 0;
  for (unsigned long long i = 0; i < 16; ++i)
    {
      last = a[i] + 8;
      if ((last & 255) == needle)
        break;
    }
  return last;
}

int
main (void)
{
  const unsigned long long a[16] __attribute__((aligned (16))) = {2, 3};
  if (f (a, 10) != 10 || f (a, 11) != 11 || f (a, 99) != 8)
    __builtin_abort ();
  return 0;
}

/* { dg-final { scan-tree-dump "LOOP VECTORIZED" "vect" } } */
