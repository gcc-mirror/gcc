/* PR tree-optimization/128648 */
/* { dg-do run } */
/* { dg-options "-O2 -floop-interchange -fdump-tree-linterchange-details" } */

int D[636];

int
main (void)
{
  for (int i = 0; i < 128; ++i)
    for (int j = 0; j < 128; ++j)
      D[i + 4 * j] = 100 * i + 10 * j;
  if (D[4] != 400)
    __builtin_abort ();
  return 0;
}

/* { dg-final { scan-tree-dump-not "Loop_pair<outer:., inner:.> is interchanged" "linterchange" } } */
