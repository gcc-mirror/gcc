/* { dg-options "-O2 -fprofile-partial-training -fdump-ipa-cp-details -fdump-ipa-inline-details -fdump-tree-optimized-details-blocks" } */

volatile int sink;
volatile int never = 0;
volatile int unk = 7;

__attribute__((noinline))
void
cold_callee (int x)
{
  sink += x + 100;
}

static void
worker (int x, int flag)
{
  sink += x * 3;
  sink += x * 5;
  sink += x * 7;
  sink += x * 11;
  sink += x * 13;
  sink += x * 17;
  sink += x * 19;
  sink += x * 23;
  sink += x * 29;
  if (flag)
    cold_callee (x);
}

__attribute__((cold, noinline))
static void
cold_caller (void)
{
  worker (42, 0);
  worker (42, 0);
}

int
main (void)
{
  for (int i = 0; i < 1000; i++)
    worker (42, 0);
  if (never)
    {
      cold_caller ();
      worker (unk, 1);
    }
  return 0;
}

/* { dg-final-use-not-autofdo { scan-ipa-dump "__builtin_unreachable/\[0-9\]+ \\(0 \\(precise\\)" "inline" } } */
/* { dg-final-use-not-autofdo { scan-ipa-dump-not "__builtin_unreachable/\[0-9\]+ \\(0 \\(estimated locally\\)" "inline" } } */
/* { dg-final-use-not-autofdo { scan-ipa-dump-not "Invalid sum" "cp" } } */
/* { dg-final-use-not-autofdo { scan-ipa-dump-not "Invalid sum" "inline" } } */
/* { dg-final-use-not-autofdo { scan-tree-dump-not "Invalid sum" "optimized" } } */
