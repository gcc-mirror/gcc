/* { dg-do compile } */
/* { dg-options "-O3 -fno-inline -fdump-ipa-cp-details -fdump-tree-optimized" } */

/* Verify that propagate_aggregate_lattice folds IPA_JF_LOAD_AGG from by-value
   readonly global aggregates as well as by-reference ones.  */

struct W { int tag; int id; int a; int b; int c; int d; };
struct T { int tag; };

static const struct W w1 = { 42, 1, 2, 3, 4, 5 };
static const struct W w2 = { 42, 2, 3, 4, 5, 6 };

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
wrapper (struct W w, int x)
{
  struct T t;
  t.tag = w.tag;
  return callee (&t, x) + sink (w.id);
}

int
entry (int x)
{
  return wrapper (w1, x) + wrapper (w2, x);
}

/* { dg-final { scan-ipa-dump "Creating a specialized node of callee/\[^\n\]* for all known contexts" "cp" } } */
/* { dg-final { scan-tree-dump-times "sink \\(" 2 "optimized" } } */
