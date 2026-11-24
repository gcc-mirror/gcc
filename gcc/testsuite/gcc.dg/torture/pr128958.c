/* { dg-do run } */

__attribute__((noipa)) int
h (int x)
{
  for (int i = 0; i < 100; i++)
    x -= 40000000;
  return x < -1900000000;
}

__attribute__((noipa)) int
g (int x)
{
  for (int i = 0; i < 100; i++)
    x += 4000000;
  return x > 1900000000;
}

int
main (void)
{
  if (h (2000000000) != 1)
    __builtin_abort ();
  if (g (1600000000) != 1)
    __builtin_abort ();
  return 0;
}
