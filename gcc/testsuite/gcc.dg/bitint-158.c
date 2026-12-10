/* PR tree-optimization/129424 */
/* { dg-do compile { target bitint } } */
/* { dg-options "-O2" } */

#if __BITINT_MAXWIDTH__ >= 256
static int g;

[[gnu::noipa]] int
foo (unsigned _BitInt(256) p, int c, unsigned _BitInt(256) *q)
{
  if (c)
    return __builtin_sub_overflow (3, g, q);
  else
    return __builtin_mul_overflow (p, g, q);
}
#endif

int
main ()
{
#if __BITINT_MAXWIDTH__ >= 256
  unsigned _BitInt(256) p;
  if (foo (5, 1, &p) != 0 || p != 3)
    __builtin_abort ();
  if (foo (42, 0, &p) != 0 || p != 0)
    __builtin_abort ();
#endif
}
