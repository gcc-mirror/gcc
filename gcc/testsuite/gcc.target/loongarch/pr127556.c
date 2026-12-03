/* { dg-do run { target int128 } } */
/* { dg-options "-Os" } */

static volatile int A = 1;
static volatile int E = 0;

__attribute__((noipa)) unsigned long long
foo_ashr (void)
{
  __int128 a = A;
  __int128 b = (__int128)(E != 0) + 4294967296LL;
  unsigned s = (unsigned)((unsigned __int128)b % 128);
  return (unsigned long long)(a >> s);
}

__attribute__((noipa)) unsigned long long
foo_lshr (void)
{
  unsigned __int128 a = (unsigned)A;
  __int128 b = (__int128)(E != 0) + 4294967296LL;
  unsigned s = (unsigned)((unsigned __int128)b % 128);
  return (unsigned long long)(a >> s);
}

__attribute__((noipa)) unsigned long long
foo_ashl (void)
{
  __int128 a = A;
  __int128 b = (__int128)(E != 0) + 4294967296LL;
  unsigned s = (unsigned)((unsigned __int128)b % 128);
  return (unsigned long long)(a << s);
}

int
main (void)
{
  if (foo_ashr () != 1ULL
      || foo_lshr () != 1ULL
      || foo_ashl () != 1ULL)
    __builtin_abort ();
  return 0;
}
