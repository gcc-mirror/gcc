/* { dg-do compile } */
/* { dg-options "-O2 -fdump-ipa-inline-details -fno-early-inlining -fno-ipa-sra" } */

typedef struct S
{
  int add_offset;
  int (*call)(int);
} S;

typedef struct Outer
{
  int dummy;
  S inner;
} Outer;

typedef struct Q
{
  int (*fn)(int);
} Q;

extern void clobber (void);
extern void work (int);

static int
target_pt (int x)
{
  return x * 3;
}

static int
target_anc (int x)
{
  return x - 5;
}

static const S s_ro = { 16, target_pt };
static const Outer o_ro = { 1, { 32, target_anc } };

static int
leaf_load (const Q *q, int x)
{
  int r = q->fn (x);
  work (r);
  work (r + 1);
  work (r + 2);
  work (r + 3);
  work (r + 4);
  return r;
}

int
other_leaf_load (const Q *q, int x)
{
  return leaf_load (q, x);
}

static int
mid_load (const S *f, int x)
{
  Q q;
  q.fn = f->call;
  return leaf_load (&q, x);
}

int
other_mid_load (const S *f, int x)
{
  return mid_load (f, x);
}

static int __attribute__((noinline))
root_pt (const S *f, int x)
{
  clobber ();
  return mid_load (f, x);
}

static int __attribute__((noinline))
root_anc (const Outer *p, int x)
{
  clobber ();
  return mid_load (&p->inner, x) + 1;
}

int
outer_pt_a (int x)
{
  return root_pt (&s_ro, x);
}

int
outer_pt_b (int x)
{
  return root_pt (&s_ro, x);
}

int
outer_anc_a (int x)
{
  return root_anc (&o_ro, x);
}

int
outer_anc_b (int x)
{
  return root_anc (&o_ro, x);
}

/* { dg-final { scan-ipa-dump "target_pt\[^\\n\]*inline copy in root_pt.constprop" "inline" } } */
/* { dg-final { scan-ipa-dump "target_anc\[^\\n\]*inline copy in root_anc.constprop" "inline" } } */
