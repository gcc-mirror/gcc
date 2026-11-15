/* { dg-do compile } */
/* { dg-options "-O3 -fdump-ipa-inline-details -fno-early-inlining -fno-ipa-sra -fno-ipa-cp" } */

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

extern void clobber (void);

static int
target_pt1 (int x)
{
  return x * x;
}

static int
target_anc1 (int x)
{
  return x + 17;
}

static const S s1 = { 16, target_pt1 };
static const Outer o1 = { 1, { 32, target_anc1 } };

/* leaf_pt1 inlines into mid_*1 before mid_*1 inlines into outer_*1, exercising
   update_indirect_edges_after_inlining across !agg_preserved edges.  */

static int
leaf_pt1 (const S *f, int x)
{
  return f->call (x);
}

int
mid_pt1 (const S *f, int x)
{
  clobber ();
  return leaf_pt1 (f, x);
}

int
mid_anc1 (const Outer *p, int x)
{
  clobber ();
  return leaf_pt1 (&p->inner, x);
}

int
outer_pt1 (int x)
{
  return mid_pt1 (&s1, x);
}

int
outer_anc1 (int x)
{
  return mid_anc1 (&o1, x);
}

/* { dg-final { scan-ipa-dump "target_pt1\[^\\n\]*inline copy in outer_pt1" "inline" } } */
/* { dg-final { scan-ipa-dump "target_anc1\[^\\n\]*inline copy in outer_anc1" "inline" } } */
