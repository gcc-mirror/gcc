/* PR tree-optimization/126460 */
/* { dg-do run } */

[[gnu::noipa]] unsigned long long
foo (int x)
{
  unsigned int u = (unsigned int) x + 1u;
  int a = (int) u;
  return (unsigned long long) a - 1;
}

int
main ()
{
#if __SIZEOF_INT__ * __CHAR_BIT__ == 32 && __SIZEOF_LONG_LONG__ * __CHAR_BIT__ == 64
  if (foo (__INT_MAX__) != 0xffffffff7fffffffULL)
    __builtin_abort ();
#endif
}
