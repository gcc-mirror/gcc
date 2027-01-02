/* { dg-require-alias "" } */
/* { dg-options "-O2 -fdump-ipa-cp-details -fdump-ipa-inline-details -fdump-tree-optimized-details-blocks" } */

volatile int sink;
volatile int never = 0;
volatile int unk = 7;

static void
ipa_inlined_helper (int x)
{
  sink += x * 2;
  sink += x * 3;
  sink += x * 5;
  sink += x * 7;
  sink += x * 11;
  sink += x * 13;
  sink += x * 17;
  sink += x * 19;
  sink += x * 23;
  sink += x * 29;
}

__attribute__((noinline))
static void
target_fn (int x)
{
  sink += x * 3;
  sink += x * 5;
  sink += x * 7;
  sink += x * 11;
  sink += x * 13;
  sink += x * 17;
  sink += x * 19;
  sink += x * 23;
}

static void target_alias (int) __attribute__((alias ("target_fn")));

__attribute__((noinline))
static void
mid (int k, int x)
{
  target_fn (x);
  sink += k * 3;
  sink += k * 5;
  sink += k * 7;
  sink += k * 11;
  sink += k * 13;
  sink += k * 17;
}

int
main (void)
{
  ipa_inlined_helper (1);
  for (int i = 0; i < 500; i++)
    mid (1, 42);
  for (int i = 0; i < 500; i++)
    mid (2, 42);
  if (never)
    {
      mid (unk, unk);
      target_alias (unk);
    }
  return 0;
}

/* { dg-final-use-not-autofdo { scan-ipa-dump "Node target_fn/\[0-9\]+ promoted to unlikely executed\\." "cp" } } */
/* { dg-final-use-not-autofdo { scan-ipa-dump-not "Invalid sum" "cp" } } */
/* { dg-final-use-not-autofdo { scan-ipa-dump-not "Invalid sum" "inline" } } */
/* { dg-final-use-not-autofdo { scan-tree-dump-not "Invalid sum" "optimized" } } */
