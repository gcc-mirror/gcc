/* PR tree-optimization/125672 */
/* { dg-do compile } */
/* { dg-options "-O2 -fdump-tree-mergediam-details" } */

/* The join of the earlier diamond holds the later condition, a float
   comparison that can trap.  */

float
f1 (float c, float d, float a, float b, float p, float q, float *o)
{
  float x = c > d ? a : b;
  o[0] = x * a;
  o[1] = x * b;
  o[2] = x * p;
  o[3] = x * q;
  float y = c > d ? p : q;
  return x + y;
}

/* The earlier diamond computes values in its arms.  */

int
f2 (int c, int d, int a, int b, int r, int s, int p, int q)
{
  int x, y, z;
  if (c > 0)
    x = a * 3;
  else
    x = b * 7;
  if (d > 0)
    z = r;
  else
    z = s;
  if (c > 0)
    y = p;
  else
    y = q;
  return x + y + z;
}

/* Merging R before the first D condition makes the later D diamond
   eligible in the same walk.  */

int
f3 (int c, int d, int a, int b, int x, int y, int p, int q, int u)
{
  int c0, d0, r, s;
  if (c > 0)
    c0 = a;
  else
    c0 = b;
  if (d > 0)
    d0 = x;
  else
    d0 = y;
  goto C1;

D1:
  if (d > 0)
    s = r;
  else
    s = u;
  return c0 + d0 + s;

C1:
  if (c > 0)
    r = p;
  else
    r = q;
  goto D1;
}

/* A diamond on the same condition that cannot be merged, because its arm
   has a call, does not hide the earlier diamond from a later diamond that
   it does not dominate.  */

void g (void);
void h (int);

int
f4 (int c, int d, int a, int b, int p, int q)
{
  int x = c > 0 ? a : b;
  if (d)
    {
      if (c > 0)
	g ();
      h (1);
      h (2);
    }
  int y = c > 0 ? p : q;
  return x + y;
}

/* { dg-final { scan-tree-dump-times "Merging diamond" 5 "mergediam" } } */
