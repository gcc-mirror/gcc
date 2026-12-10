/* PR rtl-optimization/129422 */
/* { dg-do run { target { ! ia32 } } } */
/* { dg-options "-O1 -funroll-loops" } */

unsigned long long a[64];
unsigned char b[64];

__attribute__((noipa)) void
f (unsigned int n, unsigned int x)
{
  for (unsigned int i = 0; i < n; i++)
    a[i] = i > b[i] ? i : x;
}

int
main ()
{
  unsigned long long s = 0;

  for (int i = 0; i < 64; i++)
    b[i] = 63;

  f (24, 255);

  for (int i = 0; i < 64; i++)
    s += a[i];

  if (s != 24 * 255)
    __builtin_abort ();

  return 0;
}
