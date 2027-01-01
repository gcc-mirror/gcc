/* { dg-require-effective-target lto } */
/* { dg-require-effective-target linker_plugin } */
/* { dg-require-weak-override "" } */
/* { dg-additional-sources "ipa-merge-profiles-4a.c" } */
/* { dg-options "-O2 -flto -flto-partition=one -fno-guess-branch-probability --param=profile-func-internal-id=1 -DDOJOB=1 -fdump-ipa-cgraph -fdump-ipa-icf-details-blocks -fdump-tree-optimized-details-blocks" } */

volatile int sink;
volatile int extra_cond;
volatile int one = 1;
volatile int zero = 0;

extern void call_tu2 (void);

__attribute__((noinline, weak))
void
f1 (int x)
{
  if (x)
    sink += 1;
  else
    sink += 2;
  sink += x * 3;
  sink += x * 5;
  sink += x * 7;
  sink += x * 11;
}

__attribute__((noinline, weak))
void
f2 (int x)
{
  if (x)
    sink += 1;
  else
    sink += 2;
  sink += x * 3;
  sink += x * 5;
  sink += x * 7;
  sink += x * 11;
}

int
main (void)
{
  if (zero)
    f1 (1);
  for (int i = 0; i < 500; i++)
    f2 (one);
  call_tu2 ();
  return 0;
}

/* { dg-final-use-not-autofdo { scan-wpa-ipa-dump "Giving up; number of basic block mismatch\\." "cgraph" } } */
/* { dg-final-use-not-autofdo { scan-wpa-ipa-dump "Merging profiles of f2/\[0-9\]+ count:500 \\(precise\\) to f1/\[0-9\]+ count:1000 \\(precise\\) resulting count:1500 \\(precise\\)" "cgraph" } } */
/* { dg-final-use-not-autofdo { scan-wpa-ipa-dump-not "Invalid sum" "cgraph" } } */
/* { dg-final-use-not-autofdo { scan-wpa-ipa-dump-not "Invalid sum" "icf" } } */
/* { dg-final-use-not-autofdo { scan-ltrans-tree-dump-not "Invalid sum" "optimized" } } */
