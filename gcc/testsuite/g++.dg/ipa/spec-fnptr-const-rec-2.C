/* { dg-do compile } */
/* { dg-options "-O2 -fchecking=1 -fdump-ipa-devirt" } */

/* Verify that ipa_analyze_var_static_initializer normalizes record types with
   TYPE_MAIN_VARIANT so const-qualified static initializers are tracked
   consistently with non-const ones.  */

static int
target1 (int x)
{
  return x + 17;
}

struct Ops1
{
  int (*fp) (int);
};

static const Ops1 ops1 = { target1 };

const Ops1 *
get_ops1 ()
{
  return &ops1;
}

__attribute__ ((noipa)) int
run1 (const Ops1 *p, int n)
{
  int sum = 0;
  for (int i = 0; i < n; i++)
    sum += p->fp (i);
  return sum;
}

static int
f1 (int x)
{
  return x + 1;
}

static int
f2 (int x)
{
  return x + 2;
}

struct Ops2
{
  int (*fp) (int);
};

static const Ops2 ops2_a = { f1 };
static Ops2 ops2_b = { f2 };

const Ops2 *
get_ops2_a ()
{
  return &ops2_a;
}

Ops2 *
get_ops2_b ()
{
  return &ops2_b;
}

__attribute__ ((noipa)) int
run2 (const Ops2 *p, int n)
{
  int sum = 0;
  for (int i = 0; i < n; i++)
    sum += p->fp (i);
  return sum;
}

/* { dg-final { scan-ipa-dump "Indirect call -> speculative call \[^\n\]*run1\[^\n\]* => int target1" "devirt" } } */
/* { dg-final { scan-ipa-dump-not "Indirect call -> speculative call \[^\n\]*run2" "devirt" } } */
