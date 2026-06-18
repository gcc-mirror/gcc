/* { dg-do compile } */
/* { dg-options "-O2 -fdump-tree-optimized" } */

/* a CMP b ? a - b : b - a -> +/- abs (a - b).  */

int gt_w (unsigned char a, unsigned char b)
{
  int x = a, y = b;
  return a > b ? x - y : y - x;
}

int ge_w (unsigned char a, unsigned char b)
{
  int x = a, y = b;
  return a >= b ? x - y : y - x;
}

int lt_w (unsigned char a, unsigned char b)
{
  int x = a, y = b;
  return a < b ? x - y : y - x;
}

int le_w (unsigned char a, unsigned char b)
{
  int x = a, y = b;
  return a <= b ? x - y : y - x;
}

int gt_i (int a, int b)
{
  return a > b ? a - b : b - a;
}

/* Same-width -abs must not fold.  */
int lt_i (int a, int b)
{
  return a < b ? a - b : b - a;
}

int trunc_i (long a, long b)
{
  return a > b ? (int) a - (int) b : (int) b - (int) a;
}

/* { dg-final { scan-tree-dump-times "ABS_EXPR" 5 "optimized" } } */
