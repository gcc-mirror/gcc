/* { dg-do run } */
/* { dg-options "-O3 -fno-early-inlining -fno-ipa-sra" } */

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

static int
bad_target (int x)
{
  (void) x;
  __builtin_abort ();
}

static int
good_pt (int x)
{
  return x * x;
}

static int
good_anc (int x)
{
  return x + 17;
}

static int
good_loc (int x)
{
  return x * 5;
}

static int
good_oloc (int x)
{
  return x - 3;
}

S s1 = { 16, bad_target };
Outer o1 = { 1, { 32, bad_target } };
S *escaped_s = 0;
Outer *escaped_o = 0;

__attribute__((noipa)) void
escape_s (S *p)
{
  escaped_s = p;
}

__attribute__((noipa)) void
escape_o (Outer *p)
{
  escaped_o = p;
}

__attribute__((noipa)) void
clobber (void)
{
  s1.call = good_pt;
  o1.inner.call = good_anc;
  if (escaped_s)
    escaped_s->call = good_loc;
  if (escaped_o)
    escaped_o->inner.call = good_oloc;
}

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

int
outer_loc (int x)
{
  S loc;
  escape_s (&loc);
  loc.add_offset = 1;
  loc.call = bad_target;
  return mid_pt1 (&loc, x);
}

int
outer_oloc (int x)
{
  Outer oloc;
  escape_o (&oloc);
  oloc.dummy = 1;
  oloc.inner.add_offset = 2;
  oloc.inner.call = bad_target;
  return mid_anc1 (&oloc, x);
}

int
main (void)
{
  if (outer_pt1 (7) != 49)
    __builtin_abort ();
  if (outer_anc1 (7) != 24)
    __builtin_abort ();
  if (outer_loc (7) != 35)
    __builtin_abort ();
  escaped_s = 0;
  if (outer_oloc (7) != 4)
    __builtin_abort ();
  return 0;
}
