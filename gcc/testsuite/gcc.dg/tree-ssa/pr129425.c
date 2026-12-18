/* PR tree-optimization/129425 */
/* { dg-do compile } */
/* { dg-options "-O2 -fdump-tree-lim2-details" } */

struct a { int X; int Y; };
struct a arr[100];

void test1 (int b)
{
  for (unsigned i = 0; i < 100; i++)
    {
      int nb = -b;
      arr[nb + 8].X += i;
      arr[nb + 9].X += i;
    }
}

void test2 (int b, int c)
{
  for (unsigned i = 0; i < 100; i++)
    {
      arr[b * 4 - c].X += i;
      arr[b * 4 - c + 1].X += i;
    }
}

/* { dg-final { scan-tree-dump-times "Executing store motion of" 4 "lim2" } } */
