/* { dg-do compile } */
/* { dg-options "-O2 -fdump-ipa-inline-details -fno-early-inlining -fno-ipa-sra -fno-ipa-cp" } */

typedef struct S
{
  int add_offset;
  int (*call)(int);
} S;

extern int slow (int);

static int
target_load (int x)
{
  return x * 3;
}

static const S g_s = {32, target_load};

static int
leaf_load (const S *b, int x)
{
  int (*fn)(int) = b->call;
  if (b->add_offset != 42)
    {
      x = slow (x);
      x = slow (x);
      x = slow (x);
      x = slow (x);
      x = slow (x);
      x = slow (x);
      x = slow (x);
      x = slow (x);
      x = slow (x);
      x = slow (x);
      x = slow (x);
      x = slow (x);
      x = slow (x);
      x = slow (x);
      x = slow (x);
      x = slow (x);
      x = slow (x);
      x = slow (x);
      x = slow (x);
      x = slow (x);
      x = slow (x);
      x = slow (x);
      x = slow (x);
      x = slow (x);
      x = slow (x);
      x = slow (x);
      x = slow (x);
      x = slow (x);
      x = slow (x);
      x = slow (x);
    }
  return fn (x);
}

int
other_load (const S *b, int x)
{
  return leaf_load (b, x);
}

static int
mid_load (const S *f, int x)
{
  S q;
  q.add_offset = f->add_offset + 10;
  q.call = f->call;
  return leaf_load (&q, x);
}

int
outer_load (int x)
{
  return mid_load (&g_s, x);
}

/* { dg-final { scan-ipa-dump "target_load\[^\\n\]*inline copy in outer_load" "inline" } } */
