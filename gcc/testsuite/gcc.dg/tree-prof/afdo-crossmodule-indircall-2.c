/* { dg-require-effective-target lto } */
/* { dg-additional-sources "afdo-crossmodule-indircall-2a.c afdo-crossmodule-indircall-2b.c" } */
/* { dg-options "-O3 -flto -DDOJOB=1 -fdump-ipa-afdo-details -fdump-ipa-profile_estimate-details" } */
/* { dg-require-profiling "-fauto-profile" } */

typedef int (*fn_t) (int);

extern fn_t volatile fn_a;
extern fn_t volatile fn_b;

__attribute__ ((noinline))
int
call_a (fn_t f, int x)
{
  return f (x) + 1;
}

__attribute__ ((noinline))
int
call_b (fn_t f, int x)
{
  return f (x) + 2;
}

int
main (void)
{
  volatile unsigned int sum = 0;
  fn_t fa = fn_a;
  fn_t fb = fn_b;

  for (int i = 0; i < 10000000; i++)
    sum += call_a (fa, i);

  if (call_a (fa, 10) != 32 || call_b (fb, 10) != 74)
    return 1;
  return 0;
}

/* { dg-final-use-autofdo { scan-ipa-dump "target dup_target \\(id " "afdo" } } */
/* { dg-final-use-autofdo { scan-wpa-ipa-dump "has IP profile-id \[0-9\]+ conflict\\. Giving up\\." "profile_estimate" } } */
/* { dg-final-use-autofdo { scan-wpa-ipa-dump-not "Indirect call -> speculative call \[^\n\]* => dup_target/" "profile_estimate" } } */
