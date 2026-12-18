/* { dg-do run } */
/* { dg-additional-options "-floop-interchange" } */

int b[100][8], c[100][8], a[8];
int n;

__attribute__((noipa)) void
f (void)
{
  for (int i = 0; i < 8; i++)
    {
      int s = 0;
      unsigned char k = 0;
      for (int j = 0; j < 100; j++)
	{
	  s += b[j][i] * k + c[j][i];
	  k += 128;
	}
      a[i] = s;
    }
}

__attribute__((noipa)) void
g (void)
{
  for (int i = 0; i < 8; i++)
    {
      int s = 0;
      int k = 0;
      for (int j = 0; j < 100; j++)
	{
	  s += b[j][i] * k + c[j][i];
	  k += n;
	}
      a[i] = s;
    }
}

int
main ()
{
  for (int j = 0; j < 100; j++)
    for (int i = 0; i < 8; i++)
      b[j][i] = c[j][i] = 1;
  f ();
  if (a[0] != 6500)
    __builtin_abort ();
  g ();
  if (a[0] != 100)
    __builtin_abort ();
  return 0;
}
