/* PR tree-optimization/129080 */
/* { dg-do run } */
/* { dg-options "-O2" } */

struct S { int c : 13; };

[[gnu::noipa]] int
foo (unsigned short b)
{
  struct S s;
  s.c = __builtin_bswap16 (b);
  return s.c >> 12;
}

#if __SIZEOF_INT__ * __CHAR_BIT__ == 32
[[gnu::noipa]] int
bar (unsigned long long x)
{
  return (((int) __builtin_bswap64 (x)) >> 28) & 5U;
}
#endif

#if __BITINT_MAXWIDTH__ >= 29
[[gnu::noipa]] int
baz (unsigned long long x)
{
  return (((_BitInt(29)) __builtin_bswap64 (x)) >> 28) & 5U;
}
#endif

int
main ()
{
#if __CHAR_BIT__ == 8
#if __SIZEOF_SHORT__ == 2
  if (foo (0xf7d8U) != -1)
    __builtin_abort ();
#endif
#if __SIZEOF_INT__ == 4 && __SIZEOF_LONG_LONG__ == 8
  if (bar (0x123456789abcdef0ULL) != 5
      || bar (0xd3c63c448173d0ffULL) != 4)
    __builtin_abort ();
#if __BITINT_MAXWIDTH__ >= 29
  if (baz (0x123456789abcdef0ULL) != 5
      || baz (0xd3c63c448173d0ffULL) != 0)
    __builtin_abort ();
#endif
#endif
#endif
}
