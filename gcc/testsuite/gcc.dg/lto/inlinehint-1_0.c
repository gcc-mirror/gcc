/* { dg-lto-do link } */
/* { dg-lto-options { { -O3 -flto -fdump-ipa-inline-details -fno-early-inlining -fno-partial-inlining -fno-ipa-cp-clone } } } */

extern void cond_niter_loop (int cond, int n);
extern void cond_stride_loop (int cond, int s, void **p);
extern void cond_strchr_loop (int cond, const char *s);

__attribute__((noinline))
void
caller_niter_dead (void)
{
  cond_niter_loop (0, 10);
}

__attribute__((noinline))
void
caller_niter_live (void)
{
  cond_niter_loop (1, 10);
}

__attribute__((noinline))
void
caller_stride_dead (void **p)
{
  cond_stride_loop (0, 10, p);
}

__attribute__((noinline))
void
caller_stride_live (void **p)
{
  cond_stride_loop (1, 10, p);
}

__attribute__((noinline))
void
caller_strchr_dead (void)
{
  cond_strchr_loop (0, "singleword");
}

__attribute__((noinline))
void
caller_strchr_live (void)
{
  cond_strchr_loop (1, "singleword");
}

int
main (int argc, char **argv)
{
  void *arr[10000];
  for (int i = 0; i < argc; i++)
    {
      caller_niter_dead ();
      caller_niter_live ();
      caller_stride_dead (arr);
      caller_stride_live (arr);
      caller_strchr_dead ();
      caller_strchr_live ();
      cond_niter_loop (argc - 1, argc);
      cond_stride_loop (argc - 1, argc + 1, arr);
      cond_strchr_loop (argc - 1, argv[0]);
    }
  return argv[0][0];
}

/* { dg-final { scan-wpa-ipa-dump "loop iterations:\[^\n\]*executed if:\\(op0 != 0\\)" "inline" } } */
/* { dg-final { scan-wpa-ipa-dump "loop strides:\[^\n\]*executed if:\\(op0 != 0\\)" "inline" } } */
/* { dg-final { scan-wpa-ipa-dump "loop not looping:\[^\n\]*executed if:\\(op0 != 0\\)" "inline" } } */
/* { dg-final { scan-wpa-ipa-dump-times "IPA hints:\[^\n\]*loop_iterations\[^\n\]*cross_module" 1 "inline" } } */
/* { dg-final { scan-wpa-ipa-dump-times "IPA hints:\[^\n\]*loop_stride\[^\n\]*cross_module" 1 "inline" } } */
/* { dg-final { scan-wpa-ipa-dump-times "IPA hints:\[^\n\]*cross_module\[^\n\]*loop_not_looping" 1 "inline" } } */
/* { dg-final { scan-wpa-ipa-dump-times "IPA hints:\[^\n\]*cross_module" 9 "inline" } } */
