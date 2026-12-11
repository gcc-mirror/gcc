/* { dg-do compile } */
/* { dg-options "-O2 -fdump-tree-optimized" } */

/* Multiplying a zero-extended byte by 8 cannot wrap in unsigned short, so
   comparing the product against a constant is a comparison of the byte.  */

int
f (unsigned char x)
{
  unsigned short y = x;
  y *= 8;
  return y == 64;
}

int
g (unsigned char x)
{
  unsigned short y = x;
  y *= 8;
  return y != 65;
}

/* An unsigned short operand can wrap, so the multiplication stays.  */

int
h (unsigned short x)
{
  x *= 8;
  return x == 64;
}

/* { dg-final { scan-tree-dump "x_\[0-9\]+\\(D\\) == 8" "optimized" } } */
/* { dg-final { scan-tree-dump-times " \\* 8" 1 "optimized" } } */
