/* { dg-do compile } */
/* { dg-options "-Os -fno-early-inlining -fno-ipa-sra -fno-partial-inlining -fdump-ipa-inline-details" } */

extern void unknown_fn (const char *, int);
extern volatile int g;

struct S
{
  int tag;
  const char *p;
};

static int
leaf_val (struct S s, int k)
{
  if (s.p[k] == 'Z')
    {
      unknown_fn (s.p, 1);
      unknown_fn (s.p, 2);
      unknown_fn (s.p, 3);
      unknown_fn (s.p, 4);
      unknown_fn (s.p, 5);
      unknown_fn (s.p, 6);
      unknown_fn (s.p, 7);
      unknown_fn (s.p, 8);
      g = 1;
      return 1;
    }
  return 0;
}

static int
leaf_ref (const struct S *s)
{
  if (s->p[0] == 'Z')
    {
      unknown_fn (s->p, 1);
      unknown_fn (s->p, 2);
      unknown_fn (s->p, 3);
      unknown_fn (s->p, 4);
      unknown_fn (s->p, 5);
      unknown_fn (s->p, 6);
      unknown_fn (s->p, 7);
      unknown_fn (s->p, 8);
      g = 1;
      return 1;
    }
  return 0;
}

static int
mid_ref (const struct S *s)
{
  return leaf_ref (s);
}

int
caller_val (int n, int k)
{
  struct S s;
  s.tag = 1;
  s.p = "abc" + n;
  return leaf_val (s, k);
}

int
caller_ref (int n)
{
  struct S s;
  s.tag = 2;
  s.p = "ade" + n;
  return leaf_ref (&s);
}

int
caller_mid_ref (int n)
{
  struct S s;
  s.tag = 3;
  s.p = "afg" + n;
  return mid_ref (&s);
}

int
caller_unknown (struct S s, int k)
{
  return leaf_val (s, k) + leaf_ref (&s) + mid_ref (&s);
}

int
caller_unknown2 (struct S s, int k)
{
  return leaf_val (s, k) + leaf_ref (&s);
}

/* { dg-final { scan-ipa-dump-times "Inlined leaf_val" 1 "inline" } } */
/* { dg-final { scan-ipa-dump-times "Inlined leaf_ref" 2 "inline" } } */
/* { dg-final { scan-ipa-dump-not "Inlined leaf_val\[^\n\]*into caller_unknown" "inline" } } */
/* { dg-final { scan-ipa-dump-not "Inlined leaf_ref\[^\n\]*into caller_unknown" "inline" } } */
