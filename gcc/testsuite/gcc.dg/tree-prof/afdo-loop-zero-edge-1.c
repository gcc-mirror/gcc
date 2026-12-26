/* { dg-options "-O3 -fdump-ipa-afdo-details -fdump-tree-cunroll-details" } */
/* { dg-require-profiling "-fauto-profile" } */

volatile unsigned int sink;

__attribute__ ((noinline)) unsigned int
hot_loop (unsigned int *a)
{
  unsigned int s = 0;
  for (unsigned int i = 0; i < 8; i++)
    {
      unsigned int x = a[i] * (i + 1) + (s >> 1);
      a[i] = x ^ (i + 3);
      s += x;
    }
  return s;
}

int
main (void)
{
  unsigned int a[8] = { 1, 2, 3, 4, 5, 6, 7, 8 };
  unsigned int total = 0;
  for (unsigned int iter = 0; iter < 5000000; iter++)
    total += hot_loop (a);
  sink = total;
  return total == 0;
}

/* { dg-final-use-autofdo { scan-ipa-dump-not "Annotated edge \[0-9\]+->\[0-9\]+ with count 0 \\(auto FDO\\)" "afdo" } } */
/* { dg-final-use-autofdo { scan-tree-dump "loop with 7 iterations completely unrolled" "cunroll" } } */
