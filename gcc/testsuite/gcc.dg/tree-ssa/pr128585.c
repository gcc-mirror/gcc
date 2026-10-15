/* PR tree-optimization/128585 */
/* { dg-do compile } */
/* { dg-options "-O1 -fdump-tree-optimized" } */

/* For a signed one-bit x, x ==/!= (typeof x)(x == -1) folds to a
   constant.  */

struct s1
{
  int s : 1;
};

int
f1 (struct s1 a)
{
  struct s1 b;
  struct s1 c = a;
  int t = a.s;
  b.s = (t == -1);
  int t1 = b.s;
  int t2 = c.s;
  return t2 != t1;
}

int
f2 (struct s1 a)
{
  struct s1 b;
  struct s1 c = a;
  int t = a.s;
  b.s = (t == -1);
  int t1 = b.s;
  int t2 = c.s;
  return t2 == t1;
}

/* { dg-final { scan-tree-dump-times "return 0;" 1 "optimized" } } */
/* { dg-final { scan-tree-dump-times "return 1;" 1 "optimized" } } */
