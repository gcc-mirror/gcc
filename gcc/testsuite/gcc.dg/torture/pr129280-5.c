/* { dg-do run } */
/* { dg-additional-options "-floop-interchange" } */

int b[256][8], c[256][8], a[8];

__attribute__((noipa)) void
f (void)
{
  for (int i = 0; i < 8; i++)
    {
      int s = 0, x = 0;
      unsigned char j = 0;
      do
	{
	  s += b[x][i] * 3 + c[x][i];
	  x++;
	}
      while (++j != 0);
      a[i] = s;
    }
}

int
main ()
{
  for (int j = 0; j < 256; j++)
    for (int i = 0; i < 8; i++)
      b[j][i] = c[j][i] = 1;
  f ();
  if (a[0] != 1024)
    __builtin_abort ();
  return 0;
}
