/* PR rtl-optimization/129169 */
/* { dg-do run { target int128 } } */

[[gnu::noipa]]
unsigned char
foo (unsigned c)
{
  c &= 63;
  return c * (__int128) (-__LONG_LONG_MAX__ - 1) >> 63;
}

int
main ()
{
#if __SIZEOF_LONG_LONG__ == 8 && __CHAR_BIT__ == 8
  if (foo (8) != (unsigned char) -8)
    __builtin_abort ();
#endif
}
