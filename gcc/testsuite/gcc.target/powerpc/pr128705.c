/* PR target/128705 */
/* { dg-do run } */
/* { dg-require-effective-target int128 } */
/* { dg-require-effective-target power10_hw } */
/* { dg-options "-mdejagnu-cpu=power10 -O2" } */

__attribute__((noipa)) unsigned __int128
f (unsigned short *p, unsigned __int128 d)
{
  return p[1] / d;
}

__attribute__((noipa)) unsigned __int128
f1 (unsigned int *p, unsigned __int128 d)
{
  return p[1] / d;
}

__attribute__((noipa)) unsigned __int128
f2 (unsigned char *p, unsigned __int128 d)
{
  return p[1] / d;
}

int
main (void)
{
  unsigned short a[5] = {1, 2, 3, 4, 5};
  unsigned int b[5] = {1, 2, 3, 4, 5};
  unsigned char c[5] = {1, 2, 3, 4, 5};

  if (f (a, 1) != 2)
    __builtin_abort ();
  if (f1 (b, 1) != 2)
    __builtin_abort ();
  if (f2 (c, 1) != 2)
    __builtin_abort ();

  return 0;
}
