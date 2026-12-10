/* { dg-do run { target aarch64_lut_hw } } */
/* { dg-options "-O3 -march=armv9-a+lut -mautovec-preference=asimd-only --param=aarch64-vect-unroll-limit=1" } */

#define N 1008

unsigned char a[N];
unsigned char b[N];
unsigned short c[N];
unsigned short d[N];

__attribute__ ((noipa, noinline))
unsigned char f1 (void)
{
  unsigned char res = 0;
  for (unsigned int i = 0; i < N; ++i)
    {
      unsigned char x = a[i] & b[i];
      res = x;
      if (x > 5)
	break;
    }
  return res;
}

__attribute__ ((noipa, noinline))
unsigned short f2 (void)
{
  unsigned short res = 0;
  for (unsigned int i = 0; i < N; ++i)
    {
      unsigned short x = c[i] & d[i];
      res = x;
      if (x > 5)
	break;
    }
  return res;
}

int
main (void)
{
  for (unsigned int i = 0; i < N; ++i)
    {
      a[i] = 1;
      b[i] = 1;
      c[i] = 1;
      d[i] = 1;
    }

  if (f1 () != 1 || f2 () != 1)
    __builtin_abort ();

  a[13] = 7;
  b[13] = 7;
  c[11] = 9;
  d[11] = 9;

  if (f1 () != 7 || f2 () != 9)
    __builtin_abort ();

  return 0;
}
