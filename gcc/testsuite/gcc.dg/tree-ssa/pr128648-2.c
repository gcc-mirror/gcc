/* PR tree-optimization/128648 */
/* { dg-do run } */
/* { dg-options "-O2 -floop-interchange -funswitch-loops -fdump-tree-linterchange-details" } */

unsigned p[64];

void __attribute__((noipa))
f (unsigned *q, int m, unsigned k)
{
  for (int i = 0; i < 16; i++)
    for (int j = 0; j < m; j++)
      q[i + 4 * j] = k * i + j;
}

int
main (void)
{
  f (p, 12, 100);
  /* The last store to p[x] comes from the largest i with i <= x,
     x - i a multiple of 4 and (x - i) / 4 < 12.  */
  for (int x = 0; x < 60; x++)
    {
      int i = x < 15 ? x : 12 + (x & 3);
      if (p[x] != 100 * i + (x - i) / 4)
	__builtin_abort ();
    }
  return 0;
}

/* { dg-final { scan-tree-dump-not "Loop_pair<outer:., inner:.> is interchanged" "linterchange" } } */
