/* PR tree-optimization/128648 */
/* { dg-do run } */
/* { dg-options "-O2 -floop-interchange -funswitch-loops -fdump-tree-linterchange-details" } */

int a[32], n = 2;

int
main (void)
{
  for (int j = 0; j < 3; j++)
    for (int k = 0; k < n; k++)
      a[j + 2 * k] = j;
  if (a[2] != 2)
    __builtin_abort ();
  return 0;
}

/* { dg-final { scan-tree-dump-not "Loop_pair<outer:., inner:.> is interchanged" "linterchange" } } */
