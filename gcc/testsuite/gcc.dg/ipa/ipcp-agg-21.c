/* { dg-do compile } */
/* { dg-options "-O3 -fno-early-inlining -fdump-ipa-sra -fdump-ipa-inline-details" } */

/* Verify that is_all_contexts_clone is preserved across IPA-SRA virtual
   cloning so ipa_agg_value_from_jfunc still falls back to ipcp_orig_node's
   lattices during pass_ipa_inline.  */

struct W { void (*fn) (int); int id; };
struct T { void (*fn) (int); };
struct Extra { int a; int pad[8]; };

extern int sink (int);

static void
target (int x)
{
  sink (x);
}

static const struct W w1 = { target, 1 };
static const struct W w2 = { target, 2 };

static void
callee (const struct T *t, int x)
{
  t->fn (x);
}

static int __attribute__ ((noinline))
wrapper (const struct W *w, int c, const struct Extra *e, int x)
{
  int ea = e->a;
  struct T t;
  t.fn = w->fn;
  callee (&t, x + c);
  return sink (w->id + ea);
}

int
entry (int x, int y, int z)
{
  struct Extra e1 = { y, { 0 } };
  struct Extra e2 = { z, { 0 } };
  return wrapper (&w1, 7, &e1, x) + wrapper (&w2, 7, &e2, x);
}

void
other (const struct T *t, int x)
{
  callee (t, x);
}

/* { dg-final { scan-ipa-dump "Created new node wrapper.constprop.isra" "sra" } } */
/* { dg-final { scan-ipa-dump "to direct call to target" "inline" } } */
