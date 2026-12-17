/* PR tree-optimization/104292 */
/* Test comparisons of additions whose operands are known to be zero or one.  */
/* { dg-do compile } */
/* { dg-options "-O1 -fdump-tree-optimized" } */

_Bool
bool_plus (_Bool a, _Bool b)
{
  return a + b;
}

_Bool
eq_zero (_Bool a, _Bool b)
{
  return a + b == 0;
}

_Bool
ne_zero (_Bool a, _Bool b)
{
  return a + b != 0;
}

_Bool
eq_one (_Bool a, _Bool b)
{
  return a + b == 1;
}

_Bool
ne_one (_Bool a, _Bool b)
{
  return a + b != 1;
}

_Bool
eq_two (_Bool a, _Bool b)
{
  return a + b == 2;
}

_Bool
ne_two (_Bool a, _Bool b)
{
  return a + b != 2;
}

/* Test non-Boolean operands known to be zero or one.  */

int
int_range_eq_one (int a, int b)
{
  a &= 1;
  b &= 1;
  return a + b == 1;
}

/* { dg-final { scan-tree-dump-not "\\+" "optimized" } } */
/* { dg-final { scan-tree-dump-times "\\|" 3 "optimized" } } */
/* { dg-final { scan-tree-dump-times "~" 2 "optimized" } } */
/* { dg-final { scan-tree-dump-times "&" 3 "optimized" } } */
/* { dg-final { scan-tree-dump-times "\\^" 2 "optimized" } } */
/* { dg-final { scan-tree-dump-times "==" 1 "optimized" } } */
