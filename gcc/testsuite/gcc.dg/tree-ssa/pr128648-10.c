/* PR tree-optimization/128648 */
/* { dg-do run } */
/* { dg-options "-O2 -floop-interchange" } */

#define N 32

typedef unsigned __attribute__((aligned (1), may_alias)) uint_u;

unsigned char buf[N * N + 64], ref[N * N + 64];
unsigned B[N][N][N], C[N][N][N];

#define E(q, a, i) \
  (B[q][a][i] * C[q][a][i] + (B[q][a][i] ^ C[q][a][i]) \
   + B[q][a][i] * B[q][a][i] + (B[q][a][i] | C[q][a][i]) * 3 \
   + (B[q][a][i] & C[q][a][i]) * 5 + C[q][a][i] * C[q][a][i] * 7)

void __attribute__((noipa))
f (int m)
{
  for (int i = 0; i < N; i++)
    for (int a = 0; a < N; a++)
      {
	unsigned s = 0;
	for (int q = 0; q < N; q++)
	  s += E (q, a, i);
	*(uint_u *) (buf + i * m + a) = s;
      }
}

void __attribute__((noipa))
g (void)
{
  for (int i = 0; i < N; i++)
    for (int a = 0; a < N; a++)
      {
	unsigned s = 0;
	for (int q = 0; q < N; q++)
	  s += E (q, a, i);
	*(uint_u *) (buf + i * 16 + a) = s;
      }
}

unsigned __attribute__((noipa))
red (int i, int a)
{
  unsigned s = 0;
  for (int q = 0; q < N; q++)
    s += E (q, a, i);
  return s;
}

void __attribute__((noipa))
check (int m)
{
  __builtin_memset (ref, 0, sizeof ref);
  for (int i = 0; i < N; i++)
    for (int a = 0; a < N; a++)
      *(uint_u *) (ref + i * m + a) = red (i, a);
  if (__builtin_memcmp (buf, ref, sizeof buf) != 0)
    __builtin_abort ();
  __builtin_memset (buf, 0, sizeof buf);
}

int
main (void)
{
  for (int x = 0; x < N; x++)
    for (int y = 0; y < N; y++)
      for (int z = 0; z < N; z++)
	{
	  B[x][y][z] = x * 131 + y * 17 + z * 1000;
	  C[x][y][z] = x - y + z;
	}
  f (16);
  check (16);
  g ();
  check (16);
  return 0;
}
