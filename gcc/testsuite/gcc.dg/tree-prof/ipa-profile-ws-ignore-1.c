/* { dg-require-effective-target lto } */
/* { dg-options "-O2 -flto -fdump-ipa-profile_estimate --param=hot-bb-count-ws-ignore-size=5 --param=hot-bb-count-ws-ignore-permille=0" } */

volatile long sink;
int data[16];

__attribute__ ((noinline))
static void
hot_kernel (long n)
{
  for (long i = 0; i < n; i++)
    sink = i;
}

__attribute__ ((noinline))
static void
medium_fn (int x)
{
  data[0] += x;
  data[1] += x + 1;
  data[2] += x + 2;
  data[3] += x + 3;
  data[4] += x + 4;
  data[5] += x + 5;
  data[6] += x + 6;
  data[7] += x + 7;
  sink = data[x & 7];
}

__attribute__ ((noinline))
static void
cold_fn (int x)
{
  data[8] ^= x;
  data[9] ^= x + 1;
  data[10] ^= x + 2;
  data[11] ^= x + 3;
  data[12] ^= x + 4;
  data[13] ^= x + 5;
  data[14] ^= x + 6;
  data[15] ^= x + 7;
  sink = data[8 + (x & 7)];
}

int
main (void)
{
  hot_kernel (2000000L);
  for (int i = 0; i < 1000; i++)
    medium_fn (i);
  cold_fn (1);
  return 0;
}

/* { dg-final-use-not-autofdo { scan-pgo-wpa-ipa-dump "Ignored hottest size:" "profile_estimate" } } */
/* { dg-final-use-not-autofdo { scan-pgo-wpa-ipa-dump "Determined min count: 1000 " "profile_estimate" } } */
/* { dg-final-use-not-autofdo { scan-wpa-ipa-dump-not "Node cold_fn\[^\n\]* promoted to hot\\." "profile_estimate" } } */
/* { dg-final-use-not-autofdo { scan-wpa-ipa-dump-not "Node medium_fn\[^\n\]* reduced to normal\\." "profile_estimate" } } */
