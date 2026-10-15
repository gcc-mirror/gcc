/* PR tree-optimization/127292 */
/* { dg-do compile } */
/* { dg-options "-O2 -fdump-tree-optimized" } */

int
f23 (int a)
{
  int t = a > 1;
  return t != a;
}

int
f23_1 (int a)
{
  int t;
  if (a > 1)
    t = 1;
  else
    t = 0;
  return t != a;
}

int
f23_2 (int a)
{
  int t;
  if (a > 1)
    t = 1;
  else
    t = 0;
  if (t != a)
    t = 1;
  else
    t = 0;
  return t;
}

/* (0 < 1) is true and (1 < 1) is false, so a is never equal.  */

int
f_never (int a)
{
  return (a < 1) == a;
}

/* (0 >= 1) is false and (1 >= 1) is true, so a must be 0 or 1.  */

int
f_zero_one (int a)
{
  return (a >= 1) == a;
}

/* (0 >= 0) and (1 >= 0) are true, so a must be 1.  */

int
f_one (int a)
{
  return a != (a >= 0);
}

/* { dg-final { scan-tree-dump-times "a_\[0-9\]+\\(D\\) != 0" 3 "optimized" } } */
/* { dg-final { scan-tree-dump-times "return 0;" 1 "optimized" } } */
/* { dg-final { scan-tree-dump-times "\\(unsigned int\\) a_\[0-9\]+\\(D\\);" 1 "optimized" } } */
/* { dg-final { scan-tree-dump-times "a_\[0-9\]+\\(D\\) != 1" 1 "optimized" } } */
/* { dg-final { scan-tree-dump-not "a_\[0-9\]+\\(D\\) \[<>\]=? \[01\];" "optimized" } } */
