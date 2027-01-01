/* { dg-require-effective-target fpic } */
/* { dg-options "-O2 -fPIC -fdump-ipa-icf-details -fdump-tree-optimized-details-blocks -w" } */

extern volatile int sink;
typedef int (*fn_t) (int);
volatile fn_t p1;
volatile fn_t p2;

int
f1 (int x)
{
  sink += x * 3;
  sink += x * 5;
  sink += x * 7;
  sink += x * 11;
  sink += x * 13;
  return sink;
}

int
f2 (int x)
{
  sink += x * 3;
  sink += x * 5;
  sink += x * 7;
  sink += x * 11;
  sink += x * 13;
  return sink;
}

volatile int sink;

int
main (void)
{
  p1 = f1;
  p2 = f2;
  for (int i = 0; i < 1000; i++)
    {
      f1 (i);
      f2 (i);
    }
  return 0;
}

/* { dg-final-use-not-autofdo { scan-ipa-dump "Unified; Wrapper has been created\\." "icf" } } */
/* { dg-final-use-not-autofdo { scan-ipa-dump "Function flags: count:1000 \\(precise\\) icf_merged" "icf" } } */
/* { dg-final-use-not-autofdo { scan-ipa-dump-not "Invalid sum" "icf" } } */
/* { dg-final-use-not-autofdo { scan-tree-dump-not "Invalid sum" "optimized" } } */
