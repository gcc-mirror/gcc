/* { dg-options "-O3 -c -fdump-ipa-inline-details -fno-early-inlining -fno-ipa-cp -fno-partial-inlining" } */
/* { dg-add-options bind_pic_locally } */

#include <string.h>

extern void work (int);

__attribute__((hot))
int
strchr_loop (const char *s)
{
  const char *p = s;
  for (;;)
    {
      work (*p);
      p = strchr (p, ' ');
      if (!p)
	return 1;
      p++;
    }
}

__attribute__((hot))
void
cond_strchr_loop (int cond, const char *s)
{
  if (cond)
    {
      const char *p = s;
      for (;;)
	{
	  work (*p);
	  p = strchr (p, ' ');
	  if (!p)
	    return;
	  p++;
	}
    }
}

__attribute__((hot))
void
cond_niter_loop (int cond, int n)
{
  if (cond)
    {
      for (int i = 0; i < n; i++)
	work (i);
    }
}

__attribute__((hot))
void
cond_stride_loop (int cond, int s, void **p)
{
  if (cond)
    {
      for (int i = 0; i < 10000; i += s)
	p[i] = 0;
    }
}

__attribute__((cold))
void
cold_niter_loop (int n)
{
  for (int i = 0; i < n; i++)
    work (i);
}

void
caller_strchr_one (void)
{
  strchr_loop ("singleword");
}

void
caller_strchr_many (void)
{
  strchr_loop ("two words");
}

void
caller_cond_strchr_dead (void)
{
  cond_strchr_loop (0, "singleword");
}

void
caller_cond_strchr_live (void)
{
  cond_strchr_loop (1, "singleword");
}

void
caller_cond_niter_dead (void)
{
  cond_niter_loop (0, 10);
}

void
caller_cond_niter_live (void)
{
  cond_niter_loop (1, 10);
}

void
caller_cond_stride_dead (void **p)
{
  cond_stride_loop (0, 10, p);
}

void
caller_cond_stride_live (void **p)
{
  cond_stride_loop (1, 10, p);
}

void
caller_cold_niter (void)
{
  cold_niter_loop (10);
}

/* { dg-final { scan-ipa-dump-times "loop iterations:\[^\n\]*executed if:\\(op0 != 0\\)" 2 "inline" } } */
/* { dg-final { scan-ipa-dump-times "loop strides:\[^\n\]*executed if:\\(op0 != 0\\)" 2 "inline" } } */
/* { dg-final { scan-ipa-dump-times "loop not looping:\[^\n\]*executed if:\\(op0 != 0\\)" 2 "inline" } } */
/* { dg-final { scan-ipa-dump-times "IPA hints: loop_iterations" 1 "inline" } } */
/* { dg-final { scan-ipa-dump-times "IPA hints: loop_stride" 1 "inline" } } */
/* { dg-final { scan-ipa-dump-times "IPA hints: loop_not_looping" 2 "inline" } } */
