/* PR tree-optimization/126627 */
/* { dg-do run } */
/* { dg-require-effective-target trapping } */
/* { dg-require-effective-target int32 } */
/* { dg-shouldfail "trapv" } */
/* { dg-additional-options "-ftrapv" } */

__attribute__((noipa)) int
foo (unsigned a, int *p)
{
  int s = a;
  *p = s;
  int n = -s;
  unsigned u = n;
  return (int) (a & u) < 0;
}

int
main ()
{
  int x;
  foo (0x80000000U, &x);
  return 0;
}
