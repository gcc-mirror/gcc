/* { dg-do compile } */
/* { dg-options "-O2 -fdump-tree-evrp" } */

/* X feeds both operands of C, but only the operand holding B refines X:
   b >= a + 501 >= 501, so x >= 494.  */

int
f1 (int x)
{
  if (x < 0 || x > 1000)
    return 0;
  int a = x >> 2;
  int b = x + 7;
  int c = a - b;
  if (c < -500)
    return x > 400;
  return 2;
}

int
f2 (int x)
{
  if (x < 0 || x > 1000)
    return 0;
  int a = x % 11;
  int b = x + 7;
  int c = a - b;
  if (c < -500)
    return x > 400;
  return 2;
}

int
f3 (int x)
{
  if (x < 0 || x > 1000)
    return 0;
  int a = x >> 2;
  int b = x + 7;
  int c = b - a;
  if (c > 500)
    return x > 400;
  return 2;
}

/* { dg-final { scan-tree-dump-not "> 400" "evrp" } } */
