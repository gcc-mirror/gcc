/* { dg-do run } */

#if __SIZEOF_LONG__ == 8
__attribute__((noipa)) unsigned long
f (long b)
{
  unsigned long s = 0;
  long i = 9223372036854775800;
  int g = 0;
  do
    {
      if (++g > 30)
	break;
      s += (unsigned long) i * 4;
      if (i == b)
	break;
      i = (long) ((unsigned long) i - 5);
    }
  while (i > b);
  return s + (unsigned long) i;
}
#endif

int
main (void)
{
#if __SIZEOF_LONG__ == 8
  if (f (-128) != 9223372036854765990UL)
    __builtin_abort ();
#endif
  return 0;
}
