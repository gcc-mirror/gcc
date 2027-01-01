// { dg-do compile { target c++11 } }
// { dg-options "-O2 -fno-early-inlining -fdump-ipa-inline-details -fdump-tree-optimized-details-blocks" }

extern volatile int sink;

struct Base
{
  virtual int foo (int x) = 0;
};

struct Derived : Base
{
  int foo (int x) override
  {
    sink += x;
    return x * 2;
  }
};

struct Other : Base
{
  int foo (int x) override
  {
    sink += x + 1;
    return x * 3;
  }
};

int
call_foo (Base *b, int x)
{
  int s = 0;
  for (int i = 0; i < 100; i++)
    s += b->foo (x + i);
  return s;
}

extern void opaque (Base **p);

int
main (int argc, char **argv)
{
  Derived d;
  Other o;
  Base *p = argc > 1 ? static_cast<Base *> (&d) : static_cast<Base *> (&o);
  opaque (&p);
  return call_foo (&d, 5) + call_foo (p, 6);
}

// { dg-final { scan-ipa-dump "Speculative call turned into direct call\\." "inline" } }
// { dg-final { scan-ipa-dump-not "Invalid sum" "inline" } }
// { dg-final { scan-tree-dump-not "Invalid sum" "optimized" } }
