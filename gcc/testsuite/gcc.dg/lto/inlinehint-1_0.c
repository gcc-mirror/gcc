/* { dg-lto-do link } */
/* { dg-lto-options { { -O3 -flto -fdump-ipa-inline-details -fno-early-inlining -fno-partial-inlining -fno-ipa-cp-clone } } } */

extern void cond_niter_loop (int cond, int n);
extern void cond_stride_loop (int cond, int s, void **p);

void
caller_niter_dead (void)
{
  cond_niter_loop (0, 10);
}

void
caller_niter_live (void)
{
  cond_niter_loop (1, 10);
}

void
caller_stride_dead (void **p)
{
  cond_stride_loop (0, 10, p);
}

void
caller_stride_live (void **p)
{
  cond_stride_loop (1, 10, p);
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
      cond_niter_loop (argc - 1, argc);
      cond_stride_loop (argc - 1, argc + 1, arr);
    }
  return argv[0][0];
}

/* { dg-final { scan-wpa-ipa-dump "loop iterations:\[^\n\]*executed if:\\(op0 != 0\\)" "inline" } } */
/* { dg-final { scan-wpa-ipa-dump "loop strides:\[^\n\]*executed if:\\(op0 != 0\\)" "inline" } } */
/* { dg-final { scan-wpa-ipa-dump-times "IPA hints:\[^\n\]*loop_iterations\[^\n\]*cross_module" 1 "inline" } } */
/* { dg-final { scan-wpa-ipa-dump-times "IPA hints:\[^\n\]*loop_stride\[^\n\]*cross_module" 1 "inline" } } */
/* { dg-final { scan-wpa-ipa-dump-times "IPA hints:\[^\n\]*cross_module" 6 "inline" } } */
