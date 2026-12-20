/* PR ipa/127171 */
/* { dg-do compile { target c++11 } } */
/* { dg-options "-O3 -fno-inline -fdump-ipa-cp-details" } */

/* Verify that when a polymorphic call context lattice overflows
   param_ipa_cp_value_list_size (default 8), IPA-CP recovers the most frequent
   contexts shared across multiple callers.  */

struct Base
{
  virtual int eval (int x) const = 0;
};

#define DEF_DERIVED(N) \
  struct D##N final : Base { int eval (int x) const override { return x + N; } };

DEF_DERIVED(1)
DEF_DERIVED(2)
DEF_DERIVED(3)
DEF_DERIVED(4)
DEF_DERIVED(5)
DEF_DERIVED(6)
DEF_DERIVED(7)
DEF_DERIVED(8)
DEF_DERIVED(9)

struct Hot final : Base
{
  int eval (int x) const override { return x * 3 + 7; }
};

static int
run (Base *b, int x)
{
  int acc = 0;
  for (int i = 0; i < 8; i++)
    acc += b->eval (x + i);
  return acc;
}

#define CALL_D(N) int c##N (int x) { D##N d; return run (&d, x); }
CALL_D(1)
CALL_D(2)
CALL_D(3)
CALL_D(4)
CALL_D(5)
CALL_D(6)
CALL_D(7)
CALL_D(8)
CALL_D(9)

int h1 (int x) { Hot h; return run (&h, x) + 1; }
int h2 (int x) { Hot h; return run (&h, x) + 2; }
int h3 (int x) { Hot h; return run (&h, x) + 3; }
int h4 (int x) { Hot h; return run (&h, x) + 4; }
int h5 (int x) { Hot h; return run (&h, x) + 5; }

/* { dg-final { scan-ipa-dump "Recovered 1 frequent contexts for overflowed param 0 of int run" "cp" } } */
/* { dg-final { scan-ipa-dump "Creating a specialized node of int run" "cp" } } */
