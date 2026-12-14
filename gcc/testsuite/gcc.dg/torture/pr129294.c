/* { dg-do run } */
/* { dg-additional-options "-fwrapv" } */

/* The test for PR128747 without the struct parameter.  With -fwrapv the
   (T)A +- B handling of value numbering equated (unsigned) n - 2 with a
   conversion of an n - 2 that is only computed where n > 1, and the shift
   count below lost its mask.  */

unsigned g[4];

unsigned
f0 (unsigned *p, int n, unsigned k)
{
  if (n <= 0)
    return k;
  return *p ^ f0 (&g[3], n - 1, 0);
}

unsigned
f1 (int n, unsigned k, unsigned u)
{
  return f0 (&g[n & 3], n, k) >> (u & 7);
}

int
main ()
{
  unsigned h = 1;
  for (int n = -1; n <= 7; n++)
    h = h ^ f0 (&g[1], n, 3) ^ f1 (n, 85, (unsigned) n - 2);
  if (h != 2)
    __builtin_abort ();
  return 0;
}
