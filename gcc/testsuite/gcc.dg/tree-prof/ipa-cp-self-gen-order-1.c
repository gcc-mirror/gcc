/* { dg-options "-O3 -fno-early-inlining -fprofile-partial-training --param=ipa-cp-eval-threshold=1 -fdump-ipa-cp-details -w" } */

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

__attribute__((noinline))
static void
seed_caller (void)
{
  for (int i = 0; i < 100; i++)
    f (1, 5);
}

__attribute__((no_profile_instrument_function, noinline))
static void
local_caller (void)
{
  f (1, 5);
}

int
main (void)
{
  for (int i = 0; i < 10000; i++)
    f (g_c, g_l);
  seed_caller ();
  if (never)
    local_caller ();
  return 0;
}

/* { dg-final-use-not-autofdo { scan-ipa-dump "Updating profile of self recursive clone series.*setting count of the specialized node f\\.constprop/\[0-9\]+ to \[0-9\]+ \\(adjusted\\)" "cp" } } */
/* { dg-final-use-not-autofdo { scan-ipa-dump "Updating profile of self recursive clone series.*setting count of the original node f/\[0-9\]+ to \[0-9\]+ \\(adjusted\\)" "cp" } } */
/* { dg-final-use-not-autofdo { scan-ipa-dump "Updating profile of self recursive clone series.*considering value 1 for param #0" "cp" } } */
