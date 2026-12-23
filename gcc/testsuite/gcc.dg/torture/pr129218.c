/* PR tree-optimization/129218 */
/* { dg-do run } */

__attribute__((noipa)) int
f (long g, int c, signed char b, int d)
{
  for (int j = 0; j < 8; j++)
    {
      signed char a = g;
      switch (a)
	{
	case 3:
	  b = c;
	  /* FALLTHRU */
	case -60 ... -58:
	  b = 0;
	}
      if (!(a / -3 & 128))
	d = c;
    }
  if (d != 0)
    __builtin_abort ();
  return b;
}

int
main (void)
{
  f (0, 0, 0, 3);
  return 0;
}
