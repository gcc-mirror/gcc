/* { dg-do compile } */
/* { dg-options "-O3 -fno-inline -fdump-ipa-cp-details -fdump-tree-optimized" } */

/* Verify that when an intermediate wrapper is cloned for all contexts on a
   different parameter, ipa_agg_value_from_jfunc falls back to its original
   node's scalar lattice to preserve folded readonly aggregate constants.  */

struct W { int tag; int id; };
struct T { int tag; };

static const struct W w1 = { 42, 1 };
static const struct W w2 = { 42, 2 };

extern int sink (int);

static int __attribute__ ((noinline))
callee (const struct T *t, int x)
{
  int v = t->tag;
  if (v == 42)
    return sink (x);
  return sink (x + v) + sink (x + 1) + sink (x + 2) + sink (x + 3);
}

static int __attribute__ ((noinline))
wrapper (const struct W *w, int c, int x)
{
  struct T t;
  t.tag = w->tag;
  return callee (&t, x + c) + sink (w->id + c);
}

int
entry (int x)
{
  return wrapper (&w1, 7, x) + wrapper (&w2, 7, x);
}

/* { dg-final { scan-ipa-dump "Creating a specialized node of callee/\[^\n\]* for all known contexts" "cp" } } */
/* { dg-final { scan-tree-dump-times "sink \\(" 2 "optimized" } } */
