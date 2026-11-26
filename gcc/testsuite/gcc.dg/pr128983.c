/* { dg-do compile } */
/* { dg-options "-O2 -fdump-tree-evrp" } */

int main(void)
{
  int x1 = 1;
  volatile long x2 = 0;
  int t = (int)(((x2 % -4 + 15) / 2) *
	  (-2 * x1 - (0 > x2)) + x2 % 2) >= 0;
  if (t != 0)
      __builtin_abort();
  return 0;
}

/* { dg-final { scan-tree-dump "-28, -11" "evrp" } }  */
