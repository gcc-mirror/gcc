/* { dg-require-effective-target lto } */
/* { dg-additional-sources "afdo-crossmodule-indircall-1a.c" } */
/* { dg-options "-O3 -flto -DDOJOB=1 -fdump-ipa-afdo-details -fdump-ipa-profile_estimate-details" } */
/* { dg-require-profiling "-fauto-profile" } */

typedef int (*fn_t) (int);

extern fn_t volatile global_fn;
extern fn_t volatile static_fn;

__attribute__ ((noinline))
int
call_global (fn_t f, int x)
{
  return f (x) + 1;
}

__attribute__ ((noinline))
int
call_static (fn_t f, int x)
{
  return f (x) + 2;
}

int
main (void)
{
  volatile unsigned int sum = 0;
  fn_t fg = global_fn;
  fn_t fs = static_fn;

  for (int i = 0; i < 10000000; i++)
    {
      sum += call_global (fg, i);
      sum += call_static (fs, i);
    }

  if (call_global (fg, 10) != ((10 * 3) ^ 7) + 1
      || call_static (fs, 10) != ((10 * 5) ^ 11) + 2)
    return 1;
  return 0;
}

/* { dg-final-use-autofdo { scan-ipa-dump "Attached indirect call histogram" "afdo" } } */
/* { dg-final-use-autofdo { scan-ipa-dump "target global_target \\(id " "afdo" } } */
/* { dg-final-use-autofdo { scan-ipa-dump "target static_target \\(id " "afdo" } } */
/* { dg-final-use-autofdo { scan-wpa-ipa-dump "Indirect call -> speculative call call_global/\[^\n\]* => global_target/" "profile_estimate" } } */
/* { dg-final-use-autofdo { scan-wpa-ipa-dump "Indirect call -> speculative call call_static/\[^\n\]* => static_target/" "profile_estimate" } } */
