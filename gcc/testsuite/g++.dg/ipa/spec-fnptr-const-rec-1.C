/* { dg-do compile } */
/* { dg-options "-O2 -fdump-ipa-devirt -fdump-ipa-inline -fdump-tree-optimized" } */

static int
target (int x)
{
  return x + 42;
}

struct Fn
{
  int (*fp) (int);
  __attribute__((noinline)) Fn () : fp (target) {}
  int operator() (int x) const { return fp (x); }
};

__attribute__((noipa)) int
run (const Fn &f, int n)
{
  int sum = 0;
  for (int i = 0; i < n; i++)
    sum += f (i);
  return sum;
}

extern void escape (Fn *);

int
init (int n)
{
  Fn f;
  escape (&f);
  return run (f, n);
}

/* { dg-final { scan-ipa-dump "Indirect call -> speculative call \[^\n\]*run\[^\n\]* => int target" "devirt" } } */
/* { dg-final { scan-ipa-dump "Expanding speculative call of int run" "inline" } } */
/* { dg-final { scan-tree-dump-times " \\+ 42;" 2 "optimized" } } */
