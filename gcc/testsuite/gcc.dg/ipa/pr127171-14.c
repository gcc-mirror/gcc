/* { dg-do run } */
/* { dg-options "-O2" } */

/* Regression tests for chained integral conversion signedness, controlled_uses
   synchronization across unmodified-argument-returning calls, and unwrapped
   ADDR_EXPR of static functions/variables.  */

static int static_var = 17;
static int src_var = 42;
static volatile int sink;

static __attribute__ ((noinline)) long long
callee_sign (long long z)
{
  return z + sink;
}

static __attribute__ ((noinline)) long long
caller_sign (int x)
{
  unsigned int y = (unsigned int) x;
  long long z = (long long) y;
  return callee_sign (z);
}

static __attribute__ ((noinline)) void
use1 (int *p)
{
  sink += *p;
}

static __attribute__ ((noinline)) void
use2 (int *p)
{
  sink += *p * 2;
}

static __attribute__ ((noinline)) void
pass_twice (int *p)
{
  int *q = (int *) __builtin_assume_aligned (p, 4);
  use1 (q);
  use2 (q);
}

static __attribute__ ((noinline)) void
ignore_arg (int *p)
{
  (void) p;
  sink += 1;
}

static __attribute__ ((noinline)) void
pass_memcpy_unused (int *p)
{
  int *q = (int *) __builtin_memcpy (p, &src_var, sizeof (int));
  ignore_arg (q);
}

static __attribute__ ((noinline)) int
static_fn (int x)
{
  return x + 5;
}

static __attribute__ ((noinline)) int
call_indirect (int (*fp) (int), int x)
{
  return fp (x) + sink;
}

static __attribute__ ((noinline)) int
read_ptr (int *p)
{
  return *p + sink;
}

static __attribute__ ((noinline)) int
pass_unwrapped_addrs (void)
{
  int (*fp) (int) = (int (*) (int)) __builtin_assume_aligned ((void *) &static_fn, 1);
  int *p = (int *) __builtin_assume_aligned (&static_var, 4);
  return call_indirect (fp, 10) + read_ptr (p);
}

int
main (void)
{
  if (caller_sign (-1) != (long long) (unsigned int) -1)
    __builtin_abort ();
  if (caller_sign (7) != 7LL)
    __builtin_abort ();

  pass_twice (&static_var);
  if (sink != 17 + 34)
    __builtin_abort ();

  sink = 0;
  pass_memcpy_unused (&static_var);
  if (static_var != 42 || sink != 1)
    __builtin_abort ();

  sink = 0;
  if (pass_unwrapped_addrs () != 15 + 42)
    __builtin_abort ();

  return 0;
}
