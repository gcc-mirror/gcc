/* { dg-do run { target bitint } } */

__attribute__((noinline)) int
f (signed char x)
{
  unsigned char u = x;
  signed char r = (signed char)(u << 1) | (signed char)(u >> (__CHAR_BIT__ - 1));
  return __builtin_parityg ((unsigned _BitInt(129)) r);
}

int
main (void)
{
  signed char one = 1;
  if (f (one << (__CHAR_BIT__ - 1)) != 1)
    __builtin_abort ();
  return 0;
}
