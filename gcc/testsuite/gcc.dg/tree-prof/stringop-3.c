/* { dg-options "-O2 -fno-vpt -fdump-ipa-profile-optimized -fdump-ipa-profile_estimate-details -fdump-rtl-expand" } */
/* { dg-additional-options "-mtune=generic" { target { i?86-*-* x86_64-*-* } } } */

char a[1000];
char b[1000];
int size = 1;
volatile int sizes[4] = { 8, 12, 16, 20 };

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

__attribute__((noinline))
void
do_copy (int n)
{
  __builtin_memcpy (a, b, n);
}

int
main (void)
{
  int (*p) (void);
  int i;
  for (i = 0; i < 10000; i++)
    {
      __builtin_memcpy (a, b, size * 4);
      do_copy (sizes[i & 3]);
      setp (&p, i);
      p ();
      asm ("");
    }
  return 0;
}

/* -fno-vpt disables both GIMPLE stringop VPT and RTL stringop_block_profile,
   while keeping -fprofile-values (and indirect-call speculation) enabled.  */
/* { dg-final-use-not-autofdo { scan-ipa-dump "Indirect call -> speculative call.* => a1" "profile_estimate" } } */
/* { dg-final-use-not-autofdo { scan-ipa-dump-not "Transformation done: single value" "profile" } } */
/* { dg-final-use-not-autofdo { scan-rtl-dump "symbol_ref.*\"memcpy\"" "expand" { target { i?86-*-* x86_64-*-* } } } } */
