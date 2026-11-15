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

typedef struct Q
{
  int (*fn)(int);
} Q;

static int
bad_target (int x)
{
  (void) x;
  __builtin_abort ();
}

static int
good1 (int x)
{
  return x * x + 1;
}

static int
good2 (int x)
{
  return x + 19;
}

Outer w1 = { 1, { 16, bad_target } };
Outer w2 = { 2, { 32, bad_target } };
S s3 = { 48, bad_target };

__attribute__((noipa)) int
work (int x)
{
  (void) x;
  return 0;
}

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

__attribute__((noipa)) void
init_targets (void)
{
  w1.inner.call = good1;
  w2.inner.call = good1;
  s3.call = good2;
}

int
main (void)
{
  init_targets ();
  if (entry_a (7) != 50)
    __builtin_abort ();
  if (entry_b (7) != 50)
    __builtin_abort ();
  if (entry_c1 (7) != 27)
    __builtin_abort ();
  if (entry_c2 (7) != 27)
    __builtin_abort ();
  return 0;
}
