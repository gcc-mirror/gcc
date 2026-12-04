/* PR rtl-optimization/129193 */
/* { dg-do run { target int128 } } */
/* { dg-options "-O2" } */

[[gnu::noipa]] int
foo (__int128 x)
{
  return (long) (~x >> 27) < 0;
}

int
main ()
{
  if (foo (0) != 1)
    __builtin_abort ();
  if (foo (((__int128) 1) << (26 + __SIZEOF_LONG__ * __CHAR_BIT__)) != 0)
    __builtin_abort ();
  if (foo (~(((__int128) 1) << (26 + __SIZEOF_LONG__ * __CHAR_BIT__))) != 1)
    __builtin_abort ();
  if (foo (-1) != 0)
    __builtin_abort ();
}
