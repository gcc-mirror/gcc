/* { dg-require-effective-target lto } */
/* { dg-options "-O2 -flto -fno-early-inlining -fipa-reorder-for-locality --param=lto-max-locality-partition=80 --param=lto-partition-locality-frequency-cutoff=0 -fdump-ipa-locality-clone-details -fdump-tree-optimized-details-blocks -w" } */

extern volatile int sink;

__attribute__((noinline))
void
ext_call (int x)
{
  sink += x;
}

static inline void
inlined_helper (int x)
{
  ext_call (x + 1);
}

__attribute__((noinline))
void
shared_fn (int x)
{
  sink += x;
  inlined_helper (x);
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
  ext_call (x + 2);
}

__attribute__((no_profile_instrument_function, noinline))
void
entry_local (int n)
{
  for (int i = 0; i < n; i++)
    shared_fn (i + 30);
  sink += 400;
  sink += 401;
  sink += 402;
  ext_call (40);
}

__attribute__((noinline))
void
entry2 (int n)
{
  for (int i = 0; i < n; i++)
    shared_fn (i + 20);
  sink += 300;
  sink += 301;
  sink += 302;
  ext_call (30);
}

__attribute__((noinline))
void
entry1 (int n, int flag)
{
  for (int i = 0; i < n; i++)
    shared_fn (i + 10);
  entry2 (n / 2);
  if (flag)
    entry_local (5);
  sink += 200;
  sink += 201;
  sink += 202;
  ext_call (20);
}

__attribute__((noinline))
void
entry0 (int n)
{
  for (int i = 0; i < n; i++)
    shared_fn (i);
  sink += 100;
  sink += 101;
  sink += 102;
  sink += 103;
  sink += 104;
  sink += 105;
  sink += 106;
  sink += 107;
  sink += 108;
  sink += 109;
  sink += 110;
  sink += 111;
  ext_call (10);
}

volatile int sink;

int
main (int argc, char **argv)
{
  entry0 (1000);
  entry1 (100, argc > 10);
  return 0;
}

/* { dg-final-use-not-autofdo { scan-wpa-ipa-dump "Adjusted original count to:" "locality-clone" } } */
/* { dg-final-use-not-autofdo { scan-wpa-ipa-dump-not "Adjusted original count to: uninitialized" "locality-clone" } } */
/* { dg-final-use-not-autofdo { scan-wpa-ipa-dump-not "Invalid sum" "locality-clone" } } */
/* { dg-final-use-not-autofdo { scan-ltrans-tree-dump-not "Invalid sum" "optimized" } } */
