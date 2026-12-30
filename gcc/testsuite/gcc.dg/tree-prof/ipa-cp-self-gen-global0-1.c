/* { dg-options "-O3 -fno-early-inlining --param=ipa-cp-eval-threshold=1 --param=ipa-cp-min-recursive-probability=0 --param=ipa-cp-max-recursive-depth=10 -fdump-ipa-cp-details -fdump-tree-optimized-details-blocks" } */

int array[128];
volatile int v = 0;
volatile int blah = 0;
volatile int go = 0;
volatile int toggle = 0;
volatile int g_c = 1;
volatile int g_l0 = 0;

static void
f (int c, int l)
{
  int i;
  for (i = 0; i < c; i++)
    array[i] = 455;

  v = l;
  if (l > 0 && go)
    {
      go = 0;
      if (toggle)
	{
	  for (int k = 0; k < 2; k++)
	    f (c, g_l0);
	}
      else
	{
	  for (int k = 0; k < 2; k++)
	    f (c, l - 1);
	}
    }
  blah = l;
}

__attribute__ ((noinline))
static void
seed_l12 (void)
{
  go = 1;
  toggle = 0;
  f (g_c, 12);
  go = 1;
  toggle = 1;
  f (g_c, 12);
}

int
main (void)
{
  seed_l12 ();
  return 0;
}

/* { dg-final-use-not-autofdo { scan-ipa-dump "Updating profile of self recursive clone series" "cp" } } */
/* { dg-final-use-not-autofdo { scan-ipa-dump "edge to f/\[0-9\]+ has count 1 \\(estimated locally, globally 0 adjusted\\)" "cp" } } */
/* { dg-final-use-not-autofdo { scan-ipa-dump-not "edge to f/\[0-9\]+ has count 0 \\(estimated locally, globally 0 adjusted\\)" "cp" } } */
/* { dg-final-use-not-autofdo { scan-ipa-dump-not "Invalid sum" "cp" } } */
/* { dg-final-use-not-autofdo { scan-tree-dump-not "Invalid sum" "optimized" } } */
