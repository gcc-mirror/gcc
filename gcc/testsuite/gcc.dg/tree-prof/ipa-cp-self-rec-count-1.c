/* { dg-options "-O3 -fno-early-inlining --param=ipa-cp-eval-threshold=100 -fdump-ipa-cp-details -fdump-tree-optimized-details-blocks -w" } */

extern volatile int sink;

__attribute__((noinline))
int
rec (int x, int n)
{
  sink += x;
  sink += x * 2;
  sink += x * 3;
  sink += x * 5;
  sink += x * 7;
  sink += x * 11;
  sink += x * 13;
  sink += x * 17;
  if (n > 0)
    {
      int r = rec (x + 1, n - 1);
      sink += r;
      return r + 1;
    }
  return sink;
}

__attribute__((noinline))
void
seed_caller (int n)
{
  for (int i = 0; i < 100; i++)
    rec (0, n);
}

__attribute__((noinline))
void
direct_caller (int n)
{
  for (int i = 0; i < 10000; i++)
    rec (1, n);
}

__attribute__((noinline))
void
var_caller (int v, int n)
{
  rec (v, n);
}

volatile int sink;

int
main (int argc, char **argv)
{
  seed_caller (argc + 3);
  direct_caller (argc - 1);
  var_caller (argc + 100, argc - 1);
  return 0;
}

/* { dg-final-use-not-autofdo { scan-ipa-dump "count_sum: 20501 " "cp" } } */
/* { dg-final-use-not-autofdo { scan-tree-dump-not "Invalid sum" "optimized" } } */
