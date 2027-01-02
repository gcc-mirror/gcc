/* { dg-options "-O2 -fprofile-partial-training -fno-guess-branch-probability -fdump-ipa-profile_estimate-details -fdump-ipa-inline-details" } */

volatile int sink;
volatile int never = 0;
volatile int unk = 7;

__attribute__((noinline))
static void
untrained_fn (int x)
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

__attribute__((noinline))
static void
normal_caller (int x)
{
  sink += x;
  if (never)
    untrained_fn (x);
}

int
main (void)
{
  for (int i = 0; i < 1000; i++)
    normal_caller (unk);
  return 0;
}

/* { dg-final-use-not-autofdo { scan-ipa-dump "Processing frequency untrained_fn/" "profile_estimate" } } */
/* { dg-final-use-not-autofdo { scan-ipa-dump-not "Node untrained_fn/\[0-9\]+ promoted to unlikely executed\\." "profile_estimate" } } */
/* { dg-final-use-not-autofdo { scan-ipa-dump-not "Node untrained_fn/\[0-9\]+ promoted to unlikely executed\\." "inline" } } */
/* { dg-final-use-not-autofdo { scan-ipa-dump-not "Node untrained_fn/\[0-9\]+ promoted to executed once\\." "profile_estimate" } } */
/* { dg-final-use-not-autofdo { scan-ipa-dump-not "Node untrained_fn/\[0-9\]+ promoted to executed once\\." "inline" } } */
