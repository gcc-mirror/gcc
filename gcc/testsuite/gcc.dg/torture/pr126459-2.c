/* PR tree-optimization/126459 */
/* { dg-do run } */
/* { dg-require-effective-target trapping } */
/* { dg-shouldfail "trapv" } */
/* { dg-additional-options "-ftrapv" } */

__attribute__((noipa)) int
foo (int x)
{
  return x != __INT_MAX__ - 3 ? x + 5 : -__INT_MAX__;
}

int
main ()
{
  volatile int x = __INT_MAX__;
  foo (x);
  return 0;
}
