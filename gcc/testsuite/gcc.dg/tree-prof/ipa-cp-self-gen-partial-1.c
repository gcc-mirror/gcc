/* { dg-options "-O3 -fno-early-inlining -fprofile-partial-training --param=ipa-cp-eval-threshold=1 -fdump-ipa-cp-details" } */

int array[128];
volatile int v = 0;
volatile int blah = 0;
volatile int never = 0;
volatile int cold_branch = 0;
volatile int g_c = 1;
volatile int g_l = 5;

static void
f (int c, int l)
{
  int i;
  for (i = 0; i < c; i++)
    array[i] = 455;

  v = l;
  if (l > 0)
    {
      if (cold_branch)
	f (c, l - 1);
      else
	f (c, l - 1);
    }
  blah = l;
}

__attribute__ ((noinline))
static void
cold_seed (void)
{
  f (g_c, 5);
}

int
main (void)
{
  for (int i = 0; i < 10000; i++)
    f (g_c, g_l);
  if (never)
    cold_seed ();
  return 0;
}

/* { dg-final-use-not-autofdo { scan-ipa-dump-times "Unable to fix up incoming counts for f\\.constprop/" 5 "cp" } } */
