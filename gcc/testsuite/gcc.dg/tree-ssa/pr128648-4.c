/* PR tree-optimization/128648 */
/* { dg-do run } */
/* { dg-options "-O3 -fdump-tree-linterchange-details" } */

unsigned B[50][70], D[300];

void __attribute__((noipa))
f (int s)
{
  for (int i = 0; i < 70; i++)
    for (int j = 0; j < 50; j++)
      D[j * s + i] = B[j][i];
}

void __attribute__((noipa))
g (void)
{
  for (int i = 0; i < 70; i++)
    for (int j = 0; j < 50; j++)
      D[4 * j + i] = B[j][i];
}

static void
check (int s)
{
  /* The last store to D[x] comes from the largest i with i <= x,
     x - i a multiple of S and (x - i) / S < 50.  */
  for (int x = 0; x < 49 * s + 70; x++)
    {
      int i = x < 69 ? x : 69;
      while ((x - i) % s != 0 || (x - i) / s >= 50)
	i--;
      if (D[x] != 100 * i + (x - i) / s)
	__builtin_abort ();
    }
}

int
main (void)
{
  for (int j = 0; j < 50; j++)
    for (int i = 0; i < 70; i++)
      B[j][i] = 100 * i + j;
  f (1);
  check (1);
  g ();
  check (4);
  return 0;
}

/* { dg-final { scan-tree-dump-not "Loop_pair<outer:., inner:.> is interchanged" "linterchange" } } */
