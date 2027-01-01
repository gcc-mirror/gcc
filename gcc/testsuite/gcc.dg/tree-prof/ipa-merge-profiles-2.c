/* { dg-require-effective-target lto } */
/* { dg-require-effective-target linker_plugin } */
/* { dg-require-weak-override "" } */
/* { dg-additional-sources "ipa-merge-profiles-2a.c" } */
/* { dg-options "-O2 -flto -flto-partition=one --param=profile-func-internal-id=1 -DDOJOB=1 -fdump-ipa-cgraph -fdump-ipa-icf-details -fdump-tree-optimized-details-blocks" } */

volatile int sink;
volatile int extra_cond;

typedef void (*fn_t) (int);

__attribute__((noinline))
void
t1 (int x)
{
  sink += x * 13;
}

__attribute__((noinline))
void
t2 (int x)
{
  sink += x * 17;
}

volatile fn_t g1 = t1;
volatile fn_t g2 = t2;

extern void call_tu2 (void);

__attribute__((noinline, weak))
void
f1 (fn_t fn, int x)
{
  fn (x);
  sink += x * 3;
  sink += x * 5;
  sink += x * 7;
  sink += x * 11;
}

__attribute__((noinline, weak))
void
f2 (fn_t fn, int x)
{
  fn (x);
  sink += x * 3;
  sink += x * 5;
  sink += x * 7;
  sink += x * 11;
}

int
main (void)
{
  fn_t a = g1;
  fn_t b = g2;
  for (int i = 0; i < 800; i++)
    {
      f1 (a, i);
      f2 (a, i);
    }
  for (int i = 0; i < 200; i++)
    {
      f1 (b, i);
      f2 (b, i);
    }
  call_tu2 ();
  return 0;
}

/* { dg-final-use-not-autofdo { scan-wpa-ipa-dump "Giving up; number of basic block mismatch\\." "cgraph" } } */
/* { dg-final-use-not-autofdo { scan-wpa-ipa-dump "Merging profiles of f2/\[0-9\]+ count:2000 \\(precise\\) to f1/\[0-9\]+ count:1000 \\(precise\\) resulting count:3000 \\(precise\\)" "cgraph" } } */
/* { dg-final-use-not-autofdo { scan-wpa-ipa-dump "freq:0\\.80 loop depth: 0" "icf" } } */
/* { dg-final-use-not-autofdo { scan-wpa-ipa-dump "indirect call loop depth: 0 freq:0\\.20" "icf" } } */
/* { dg-final-use-not-autofdo { scan-wpa-ipa-dump-not "Invalid sum" "cgraph" } } */
/* { dg-final-use-not-autofdo { scan-wpa-ipa-dump-not "Invalid sum" "icf" } } */
/* { dg-final-use-not-autofdo { scan-ltrans-tree-dump-not "Invalid sum" "optimized" } } */
