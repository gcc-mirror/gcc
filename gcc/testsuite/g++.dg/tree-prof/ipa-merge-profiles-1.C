/* { dg-options "-O2 -fdump-ipa-icf-details -fdump-tree-optimized-details-blocks" } */

volatile int sink;

struct Base {
  virtual void v (int x) = 0;
};

struct D1 : Base {
  __attribute__((noinline))
  void v (int x) { sink += x * 13; sink += x * 17; sink += x * 19; }
};

struct D2 : Base {
  __attribute__((noinline))
  void v (int x) { sink += x * 13; sink += x * 17; sink += x * 19; }
};

static __attribute__((noinline))
void f1 (Base *a, Base *b, int x)
{
  a->v (x);
  b->v (x);
  sink += x * 3;
  sink += x * 5;
  sink += x * 7;
  sink += x * 11;
}

static __attribute__((noinline))
void f2 (Base *a, Base *b, int x)
{
  a->v (x);
  b->v (x);
  sink += x * 3;
  sink += x * 5;
  sink += x * 7;
  sink += x * 11;
}

D1 d1;
D2 d2;
Base *volatile p1 = &d1;
Base *volatile p2 = &d2;

int main ()
{
  Base *a1 = p1, *a2 = p2;
  for (int i = 0; i < 1000; i++)
    {
      f1 (a1, a1, i);
      f2 (a1, a2, i);
    }
  return 0;
}

/* { dg-final-use-not-autofdo { scan-ipa-dump "Semantic equality hit:.*f1.*->.*f2" "icf" } } */
/* { dg-final-use-not-autofdo { scan-ipa-dump "num speculative call targets: 2" "icf" } } */
/* { dg-final-use-not-autofdo { scan-ipa-dump-not "Invalid sum" "icf" } } */
/* { dg-final-use-not-autofdo { scan-tree-dump-not "Invalid sum" "optimized" } } */
