/* PR tree-optimization/128648 */
/* { dg-do run } */
/* { dg-options "-O2 -floop-interchange" } */

long A[64], R[64], B[12][16][16], C[12][16][16];

#define E(k, j, i) \
  (B[k][j][i] * C[k][j][i] + i + (B[k][j][i] ^ C[k][j][i]) \
   + B[k][j][i] * B[k][j][i] + C[k][j][i] * 3)

void __attribute__((noipa))
f (void)
{
  for (int i = 0; i < 16; i++)
    for (int j = 0; j < 16; j++)
      {
	long s = 0;
	for (int k = 0; k < 12; k++)
	  s += E (k, j, i) + A[2 * j];
	A[2 * j] = s;
      }
}

void __attribute__((noipa))
g (void)
{
  for (int i = 0; i < 16; i++)
    for (int j = 0; j < 16; j++)
      {
	long s = 100000;
	for (int k = 0; k < 12; k++)
	  {
	    long t = E (k, j, i) + A[2 + 3 * j];
	    s = s < t ? s : t;
	  }
	A[2 + 3 * j] = s;
      }
}

long __attribute__((noipa))
sum (int i, int j, long a)
{
  long s = 0;
  for (int k = 0; k < 12; k++)
    s += E (k, j, i) + a;
  return s;
}

long __attribute__((noipa))
min (int i, int j, long a)
{
  long s = 100000;
  for (int k = 0; k < 12; k++)
    {
      long t = E (k, j, i) + a;
      s = s < t ? s : t;
    }
  return s;
}

void
init (void)
{
  long *b = B[0][0], *c = C[0][0];
  for (unsigned x = 0; x < sizeof B / sizeof (long); x++)
    {
      b[x] = x * 7 % 5;
      c[x] = x * 3 % 4;
    }
  for (int x = 0; x < 64; x++)
    A[x] = R[x] = x % 3;
}

int
main (void)
{
  init ();
  f ();
  for (int i = 0; i < 16; i++)
    for (int j = 0; j < 16; j++)
      R[2 * j] = sum (i, j, R[2 * j]);
  if (__builtin_memcmp (A, R, sizeof A) != 0)
    __builtin_abort ();
  init ();
  g ();
  for (int i = 0; i < 16; i++)
    for (int j = 0; j < 16; j++)
      R[2 + 3 * j] = min (i, j, R[2 + 3 * j]);
  if (__builtin_memcmp (A, R, sizeof A) != 0)
    __builtin_abort ();
  return 0;
}
