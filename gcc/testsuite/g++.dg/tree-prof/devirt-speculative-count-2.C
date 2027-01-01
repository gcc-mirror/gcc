/* { dg-options "-O2 -fno-ipa-profile -fno-ipa-cp -fno-ipa-sra -fdevirtualize-speculatively -fdump-ipa-devirt-details -fdump-ipa-inline-details" } */

volatile int sink;

struct Base
{
  virtual int foo (int x) = 0;
};

struct D1 : Base
{
  __attribute__((noinline))
  int foo (int x)
  {
    sink += x + 1;
    return x + 1;
  }
};

struct D2 : Base
{
  __attribute__((noinline))
  int foo (int x)
  {
    sink += x + 2;
    return x + 2;
  }
};

struct D3 : Base
{
  __attribute__((noinline))
  int foo (int x)
  {
    sink += x + 3;
    return x + 3;
  }
};

__attribute__((noinline, hot))
int
bar (Base *b, int x)
{
  return b->foo (x);
}

D1 d1;
D2 d2;
D3 d3;
Base *volatile p1 = &d1;
Base *volatile p2 = &d2;
Base *volatile p3 = &d3;

int
main ()
{
  int r = bar (p1, 1) + bar (p2, 2);
  r += p3->foo (3);
  return r == 0;
}

/* { dg-final-use-not-autofdo { scan-ipa-dump "devirtualized call in .*bar.* to 3 targets" "devirt" } } */
/* { dg-final-use-not-autofdo { scan-ipa-dump "Calls: \[^\n\]*\\(speculative\\) \\(\[^\n\]*,0\\.00 per call\\)" "devirt" } } */
/* { dg-final-use-not-autofdo { scan-ipa-dump-not "Invalid sum" "devirt" } } */
/* { dg-final-use-not-autofdo { scan-ipa-dump-not "Invalid sum" "inline" } } */
