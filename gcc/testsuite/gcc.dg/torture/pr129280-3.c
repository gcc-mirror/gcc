/* { dg-do run } */
/* { dg-require-effective-target int32plus } */
/* { dg-additional-options "-floop-interchange -fwrapv" } */

int b[100][8], c[100][8], a[8], z[1];

__attribute__((noipa)) void
f (void)
{
  for (int i = 0; i < 8; i++)
    {
      int s = 0;
      signed char k = 0;
      for (int j = 0; j < 100; j++)
	{
	  s += b[j][i] * k + c[j][i];
	  k += 64;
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
	  s += b[j][i] * (k < 0) + c[j][i];
	  k = k + 0x80000000u;
	}
      a[i] = s;
    }
}

__attribute__((noipa)) void
h (long n)
{
  for (int i = 0; i < 8; i++)
    {
      int s = 0;
      int *p = z;
      for (int j = 0; j < 100; j++)
	{
	  s += b[j][i] * (p - z) + c[j][i];
	  p += n;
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
  if (a[0] != -3100)
    __builtin_abort ();
  g ();
  if (a[0] != 150)
    __builtin_abort ();
  h (0);
  if (a[0] != 100)
    __builtin_abort ();
  return 0;
}
