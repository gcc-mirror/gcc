/* { dg-do run } */

__attribute__ ((noipa)) int
f (int i, int j, int k)
{
  int buf[64];
  for (int m = 0; m < 64; m++)
    buf[m] = m * k;
  int n = (j + 16) - (i << 3);
  return *(int *) ((char *) buf + n);
}

int
main (void)
{
  if (f (0, 0, 1) != 16 / sizeof (int))
    __builtin_abort ();
  return 0;
}
