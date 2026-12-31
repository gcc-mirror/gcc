/* PR tree-optimization/129916 */
/* { dg-do run } */

int p = 1, a[128];

int
main ()
{
#if __CHAR_BIT__ == 8 && __SIZEOF_INT__ > 1
  int k = 0;
  unsigned char b = p ? 11 : 255;
  int t = b - 254;
  for (signed char i = t + 256; i; i--)
    {
      if (i & 1)
	a[i] = 1;
      else
	a[i] = 2;
      k++;
    }
  if (k != 13)
    __builtin_abort ();
#endif
  return 0;
}
