// { dg-do compile { target c++11 } }
// { dg-options "-O2 -fdump-ipa-devirt-details -fdump-tree-optimized-details-blocks" }

extern volatile int sink;

struct Base
{
  virtual int foo (int x) = 0;
};

struct D1 : Base
{
  __attribute__((noinline))
  int foo (int x) override
  {
    sink += x + 1;
    return x + 1;
  }
};

struct D2 : Base
{
  __attribute__((noinline))
  int foo (int x) override
  {
    sink += x + 2;
    return x + 2;
  }
};

__attribute__((noinline))
int
bar (Base *b, int x)
{
  return b->foo (x);
}

int
main (int argc, char **argv)
{
  D1 d1;
  D2 d2;
  return bar (argc > 1 ? static_cast<Base *> (&d1) : static_cast<Base *> (&d2),
	      argc);
}

// { dg-final { scan-ipa-dump "Calls: \[^\n\]*\\(speculative\\) \\(\[^\n\]+,(\[0-9\]+\\.\[0-9\]+ per call)\\)\[^\n\]*\\(speculative\\) \\(\[^\n\]+,\\1\\)" "devirt" } }
// { dg-final { scan-ipa-dump-not "Invalid sum" "devirt" } }
// { dg-final { scan-tree-dump-not "Invalid sum" "optimized" } }
