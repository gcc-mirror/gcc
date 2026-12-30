/* { dg-do compile { target lp64 } } */
/* { dg-options "-O3 -fno-early-inlining -fno-ipa-sra -fdump-ipa-inline-details" } */

/* Verify that ipa_agg_value_from_jfunc does not truncate a 4 GiB
   load_agg.offset modulo 2^32 when looking up ipcp_transformation entries.  */

struct S { void (*fn) (void); };
struct Huge {
  struct S at_zero;
  char pad[0x100000000ULL - sizeof (struct S)];
  struct S at_4g;
};

extern int sink (int);

static void
bad (void)
{
  sink (999);
}

static void
callee (const struct S *s)
{
  s->fn ();
}

static void
mid (const struct S *q)
{
  struct S t;
  t.fn = q->fn;
  callee (&t);
}

static void __attribute__ ((noinline))
wrapper (const struct Huge *p, int c, int flag)
{
  if (flag)
    for (int k = 0; k < 100; k++)
      mid (&p->at_4g);
  else if (c == 99)
    p->at_zero.fn ();
  else
    sink (0);
  for (int i = 0; i < c; i++)
    sink (i);
}

int
entry (int flag, const struct Huge *other, int c)
{
  if (flag)
    {
      struct S s;
      s.fn = bad;
      wrapper ((const struct Huge *) &s, 42, flag);
    }
  else
    wrapper (other, c, flag);
  return 0;
}

/* { dg-final { scan-ipa-dump-not "to direct call.*bad" "inline" } } */
