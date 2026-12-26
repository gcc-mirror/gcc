/* { dg-options "-O2 -fdump-ipa-afdo-details" } */
/* { dg-require-profiling "-fauto-profile" } */

/* Verify that afdo_can_infer_zero_edge_p protects single-BB self-loops
   (num_nodes == 1, where nonzero_body_loops has no non-header body block)
   from having their backedge annotated with count 0.  */

volatile unsigned int sink;

__attribute__ ((noinline)) unsigned int
hot_self_loop (unsigned int *a, unsigned int n)
{
  unsigned int s = 0;
  unsigned int i = 0;
  do
    {
      unsigned int x = a[i] * (i + 1) + (s >> 1);
      a[i] = x ^ (i + 3);
      s += x;
      i++;
    }
  while (i < n);
  return s;
}

int
main (void)
{
  unsigned int a[8] = { 1, 2, 3, 4, 5, 6, 7, 8 };
  volatile unsigned int n = 8;
  unsigned int total = 0;
  for (unsigned int iter = 0; iter < 5000000; iter++)
    total += hot_self_loop (a, n);
  sink = total;
  return total == 0;
}

/* { dg-final-use-autofdo { scan-ipa-dump-not "Annotated edge \[0-9\]+->\[0-9\]+ with count 0 \\(auto FDO\\)" "afdo" } } */
