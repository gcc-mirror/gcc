/* { dg-do compile } */
/* { dg-options "-O2 -fno-early-inlining -fno-semantic-interposition -fno-speculatively-call-stored-functions -fdump-ipa-cp -fdump-ipa-inline" } */

struct S
{
  int (*fn) (int);
};

struct Wrap
{
  int pad;
  struct S s;
};

static int
f1 (int x)
{
  return x + 13;
}

static int
f2 (int x)
{
  return x + 29;
}

int
call_it (const struct S *s, int x)
{
  return s->fn (x);
}

static __attribute__((noinline)) int
outer_pt (const struct S *s, int x)
{
  return call_it (s, x);
}

static __attribute__((noinline)) int
outer_anc (const struct Wrap *w, int x)
{
  return call_it (&w->s, x);
}

int
entry_pt (int x)
{
  struct S s;
  s.fn = f1;
  return outer_pt (&s, x);
}

int
entry_anc (int x)
{
  struct Wrap w;
  w.pad = 1;
  w.s.fn = f2;
  return outer_anc (&w, x);
}

/* { dg-final { scan-ipa-dump "Discovered an indirect call to a known target \\(call_it/\[^\n\]*-> f1/" "inline" } } */
/* { dg-final { scan-ipa-dump "Discovered an indirect call to a known target \\(call_it/\[^\n\]*-> f2/" "inline" } } */
/* { dg-final { scan-ipa-dump "Function f1/\[^\n\]* is inline copy in outer_pt.constprop" "inline" } } */
/* { dg-final { scan-ipa-dump "Function f2/\[^\n\]* is inline copy in outer_anc.constprop" "inline" } } */
