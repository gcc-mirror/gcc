/* { dg-do compile } */
/* { dg-options "-Os -fno-early-inlining -fno-partial-inlining -fdump-ipa-inline-details" } */

extern void unknown_fn (const char *, int);
extern volatile int g;

static int
leaf (const char *p)
{
  if (*p == 'Z')
    {
      unknown_fn (p, 1);
      unknown_fn (p, 2);
      unknown_fn (p, 3);
      unknown_fn (p, 4);
      unknown_fn (p, 5);
      unknown_fn (p, 6);
      unknown_fn (p, 7);
      unknown_fn (p, 8);
      g = 1;
      return 1;
    }
  return 0;
}

static int
mid (const char *q, int m)
{
  return leaf (q + m);
}

int
caller1 (int n, int m)
{
  return mid ("abc" + n, m);
}

int
caller2 (int n, int c)
{
  const char *p = c ? "abc" + n : "abc" + 1;
  return leaf (p);
}

int
caller_unknown (const char *p)
{
  return leaf (p) + mid (p, 1);
}

/* { dg-final { scan-ipa-dump-times "Inlined leaf" 2 "inline" } } */
/* { dg-final { scan-ipa-dump-not "Inlined leaf\[^\n\]*into caller_unknown" "inline" } } */
