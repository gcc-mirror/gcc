/* { dg-options "-O2 -fvpt -fno-profile-values -fdump-ipa-profile-optimized" } */

int a[1000];
int b[1000];
int size = 1;
int max = 10000;

static int
a1 (void)
{
  return 10;
}

static int
a2 (void)
{
  return 0;
}

typedef int (*tp) (void);
static tp aa[] = { a2, a1, a1, a1, a1 };

void
setp (int (**pp) (void), int i)
{
  if (!i)
    *pp = aa[i];
  else
    *pp = aa[(i & 2) + 1];
}

int
main (void)
{
  int (*p) (void);
  int i;
  for (i = 0; i < max; i++)
    {
      __builtin_memcpy (a, b, size * sizeof (a[0]));
      setp (&p, i);
      p ();
      asm ("");
    }
  return 0;
}

/* { dg-final-use-not-autofdo { scan-ipa-dump-not "Indirect call -> direct call" "profile" } } */
/* { dg-final-use-not-autofdo { scan-ipa-dump-not "Transformation done: single value" "profile" } } */
