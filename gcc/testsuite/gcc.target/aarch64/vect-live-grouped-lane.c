/* { dg-do run } */
/* { dg-options "-O3 -march=armv8-a -fno-vect-cost-model -fdump-tree-vect-details" } */

/* The live lane in the final vector belongs to the second scalar iteration,
   rather than being padding after the two-element SLP group.  */
__attribute__((noipa)) int
f (const int *restrict in, int *restrict out, unsigned n)
{
  int last = 0;
  for (unsigned i = 0; i < n; ++i)
    {
      last = in[2 * i];
      out[2 * i] = last + 1;
      out[2 * i + 1] = in[2 * i + 1] + 2;
    }
  return last;
}

int
main (void)
{
  const int in[] = { 1, 10, 2, 20, 3, 30, 4, 40 };
  const int expected[] = { 2, 12, 3, 22, 4, 32, 5, 42 };
  int out[8];
  if (f (in, out, 4) != 4
      || __builtin_memcmp (out, expected, sizeof out))
    __builtin_abort ();
  return 0;
}

/* { dg-final { scan-tree-dump "vectorized using 16 byte vectors" "vect" } } */
