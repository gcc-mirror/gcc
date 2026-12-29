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

static int
wrapper (void)
{
  return strchr_loop ("singleword");
}

int
caller (int n)
{
  int acc = 0;
  for (int i = 0; i < n; i++)
    acc += wrapper ();
  return acc;
}

int
other_caller (void)
{
  return strchr_loop ("two words");
}

/* { dg-final { scan-ipa-dump "Inlined wrapper\[^\n\]* into caller/" "inline" } } */
/* { dg-final { scan-ipa-dump "IPA hints: loop_not_looping" "inline" } } */
