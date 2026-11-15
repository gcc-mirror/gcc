/* { dg-do compile } */
/* { dg-options "-O3 -fdump-ipa-cp-details -fno-early-inlining -fno-ipa-sra" } */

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

extern int work (int);

static int
target1 (int x)
{
  return x * x + 1;
}

static int
target2 (int x)
{
  return x + 19;
}

static const Outer w1 = { 1, { 16, target1 } };
static const Outer w2 = { 2, { 32, target1 } };
static const S s3 = { 48, target2 };

/* Chain 1: two distinct readonly globals w1, w2 with identical inner.call
   propagate through step1 and uncloned step2 (multi-value scalar lattice) to
   step3 via IPA_JF_LOAD_AGG.  */

static int __attribute__((noinline))
step3 (const Q *q, int x)
{
  return q->fn (x);
}

static int __attribute__((noinline))
step2 (const S *s, int x)
{
  Q q;
  q.fn = s->call;
  int r = step3 (&q, x);
  r += work (r);
  r += work (r);
  r += work (r);
  r += work (r);
  r += work (r);
  return r;
}

static int __attribute__((noinline))
step1 (const Outer *p, int x)
{
  int r = step2 (&p->inner, x);
  r += work (r);
  r += work (r);
  r += work (r);
  r += work (r);
  r += work (r);
  return r;
}

int
entry_a (int x)
{
  return step1 (&w1, x);
}

int
entry_b (int x)
{
  return step1 (&w2, x);
}

/* Chain 2: single readonly global s3 specializes mid_spec (known_csts) before
   leaf_spec evaluates the IPA_JF_LOAD_AGG item against known_csts.  */

static int __attribute__((noinline))
leaf_spec (const Q *q, int x)
{
  return q->fn (x) + 1;
}

int
other_leaf_spec (const Q *q, int x)
{
  return leaf_spec (q, x);
}

static int __attribute__((noinline))
mid_spec (const S *s, int x)
{
  Q q;
  q.fn = s->call;
  return leaf_spec (&q, x);
}

int
other_mid_spec (const S *s, int x)
{
  return mid_spec (s, x);
}

int
entry_c1 (int x)
{
  return mid_spec (&s3, x);
}

int
entry_c2 (int x)
{
  return mid_spec (&s3, x);
}

/* { dg-final { scan-ipa-dump-times "Discovered an indirect call to a known target" 2 "cp" } } */
