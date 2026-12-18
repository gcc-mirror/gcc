/* PR tree-optimization/129565 */
/* { dg-do run } */
/* { dg-options "-O2 -fnon-call-exceptions" } */

int x, y;

__attribute__((noipa)) int
foo (int a)
{
  x = 0;
  y = 0;
  asm volatile goto ("test{l} %0, %0\n\tjne %l[lab]" : : "r" (a) : : lab);
  x = 1;
  y = 1;
lab:
  return x;
}

int
main ()
{
  x = 7;
  y = 7;
  if (foo (0) != 1 || x != 1 || y != 1)
    __builtin_abort ();
  x = 7;
  y = 7;
  if (foo (1) != 0 || x != 0 || y != 0)
    __builtin_abort ();
}
