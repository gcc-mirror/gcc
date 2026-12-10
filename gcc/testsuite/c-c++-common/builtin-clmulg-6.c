/* PR middle-end/129420 */
/* { dg-do run } */
/* { dg-options "-O2" } */

[[gnu::noipa]] void
foo (long a, long b, long c, long d, long e, long f, long x, long y)
{
}

[[gnu::noipa]] unsigned long
bar (long a, long b, long c, long d, long e, long f, long x, long y)
{
  return x + y;
}

[[gnu::noipa]] unsigned long
baz (unsigned long p)
{
  foo (0, 0, 0, 0, 0, 0, 0, 0);
  unsigned long r = __builtin_clmulg (p, 0xffffUL);
  return bar (0, 0, 0, 0, 0, 0, r, 0);
}

int
main ()
{
  if (baz (1) != 0xffffUL)
    __builtin_abort ();
}
