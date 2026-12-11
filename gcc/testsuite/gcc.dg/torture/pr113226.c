/* { dg-do run { target int32plus } } */

/* Check that certain operations with certain constant operands on
   long long values are correctly compiled, as opposed to
   e.g. truncated, for any bug-related reason, like truncation of the
   operator size.  */

typedef long long ll;
typedef unsigned long long ull;

__attribute__ ((__noipa__))
ll foo_m100 (ll a)
{
  return a - 100ll;
}

__attribute__ ((__noipa__))
ll foo_m64 (ll a)
{
  return a - 64ll;
}

__attribute__ ((__noipa__))
ll foo_m126 (ll a)
{
  return a - 126ll;
}

__attribute__ ((__noipa__))
ll foo_p64 (ll a)
{
  return a + 64ll;
}

__attribute__ ((__noipa__))
ll foo_p126 (ll a)
{
  return a + 126ll;
}

__attribute__ ((__noipa__))
ull foo_and_msb (ull a)
{
  return a & 0x7fffffffULL;
}

__attribute__ ((__noipa__))
ull foo_and_lsb (ull a)
{
  return a & 0xffffff80ULL;
}

int
main ()
{
  if (foo_m100 (0) != -100ll)
    __builtin_abort ();

  if (foo_m64 (0) != -64ll)
    __builtin_abort ();

  if (foo_m126 (0) != -126ll)
    __builtin_abort ();

  if (foo_p64 (0xffffffffll) != 0x10000003fll)
    __builtin_abort ();

  if (foo_p126 (0xffffffffll) != 0x10000007dll)
    __builtin_abort ();

  /* The following are included as incidental coverage for similar or
     adjacent patterns: they don't trigger the original bug. */
  if (foo_and_msb (0x180000001ULL) != 1ULL)
    __builtin_abort ();

  if (foo_and_lsb (0x180000085ULL) != 0x80000080ULL)
    __builtin_abort ();

  return 0;
}
