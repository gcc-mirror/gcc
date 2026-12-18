/* { dg-do run } */
/* { dg-additional-options "-floop-interchange -ffast-math" } */

float b[100][8], c[100][8], a[8];

__attribute__((noipa)) void
f (float k)
{
  for (int i = 0; i < 8; i++)
    {
      float s = 0;
      float t = k;
      for (int j = 0; j < 100; j++)
	{
	  s += b[j][i] * t + c[j][i];
	  t += 1.0f;
	}
      a[i] = s;
    }
}

int
main ()
{
  for (int j = 0; j < 100; j++)
    for (int i = 0; i < 8; i++)
      c[j][i] = 1;
  f (1e30f);
  if (a[0] != 100)
    __builtin_abort ();
  return 0;
}
