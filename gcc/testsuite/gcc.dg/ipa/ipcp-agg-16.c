/* { dg-do compile } */
/* { dg-options "-O3 -fno-early-inlining -fno-ipa-cp-clone -fno-ipa-sra --param ggc-min-expand=0 --param ggc-min-heapsize=0 -fdump-ipa-inline-details" } */

/* Verify that trees referenced only by ipcp_cst_values_pool survive GGC
   between pass_ipa_cp and pass_ipa_inline.  */

struct Inner { int x; };
struct Outer { int pad; int pad2; struct Inner in; };

static const struct Outer w1 = { 1, 2, { 42 } };
static const struct Outer w2 = { 3, 4, { 42 } };

extern int sink (int);

static int
leaf (const struct Inner *p, int n)
{
  int v = p->x;
  if (v == 42)
    return sink (n);
  return sink (n + 1) + sink (n + 2) + sink (n + 3) + sink (n + 4);
}

static int __attribute__ ((noinline))
step2 (const struct Inner *p, int n)
{
  struct Inner tmp;
  tmp.x = p->x;
  return leaf (&tmp, n);
}

static int __attribute__ ((noinline))
step1 (const struct Outer *o, int n)
{
  return step2 (&o->in, n);
}

int
e1 (int n)
{
  return step1 (&w1, n) + step1 (&w2, n);
}

int
e2 (const struct Inner *p, int n)
{
  return leaf (p, n);
}

/* { dg-final { scan-ipa-dump "Known to be false:\[^\n\]*op0\\\[ref offset: 0\\\] != 42" "inline" } } */
