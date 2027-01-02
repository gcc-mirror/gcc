/* { dg-require-effective-target lto } */
/* { dg-options "-O2 -flto -fno-early-inlining -fno-ipa-cp -fipa-reorder-for-locality --param=lto-max-locality-partition=80 --param=lto-partition-locality-frequency-cutoff=0 -fdump-ipa-locality-clone-details -fdump-tree-optimized-details-blocks -w" } */

extern volatile int sink;

__attribute__((noinline))
void
ext_call (int x)
{
  sink += x;
}

void shared_fn (int x, int depth);

static inline void
rec_helper (int x, int depth)
{
  if (depth > 0)
    shared_fn (x + 1, depth - 1);
}

__attribute__((noinline))
void
shared_fn (int x, int depth)
{
  sink += x;
  rec_helper (x, depth);
  sink += x * 2; sink += x * 3; sink += x * 5; sink += x * 7;
  sink += x * 11; sink += x * 13; sink += x * 17; sink += x * 19;
  sink += x * 23; sink += x * 29;
  ext_call (x + 2);
}

__attribute__((noinline))
void
entry1 (int n)
{
  for (int i = 0; i < n; i++)
    shared_fn (i + 10, 9);
  sink += 200; sink += 201; sink += 202;
  ext_call (20);
}

__attribute__((noinline))
void
entry0 (int n)
{
  for (int i = 0; i < n; i++)
    shared_fn (i, 9);
  sink += 100; sink += 101; sink += 102; sink += 103;
  sink += 104; sink += 105; sink += 106; sink += 107;
  sink += 108; sink += 109; sink += 110; sink += 111;
  ext_call (10);
}

volatile int sink;

int
main (void)
{
  entry0 (1000);
  entry1 (100);
  return 0;
}

/* { dg-final-use-not-autofdo { scan-wpa-ipa-dump "Inline cloned" "locality-clone" } } */
/* { dg-final-use-not-autofdo { scan-wpa-ipa-dump "Adjusted original count to: 1000 " "locality-clone" } } */
/* { dg-final-use-not-autofdo { scan-wpa-ipa-dump "Adjusted clone count to: 10000 " "locality-clone" } } */
/* { dg-final-use-not-autofdo { scan-wpa-ipa-dump-not "Invalid sum" "locality-clone" } } */
/* { dg-final-use-not-autofdo { scan-ltrans-tree-dump-not "Invalid sum" "optimized" } } */
