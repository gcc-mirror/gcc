/* PR tree-optimization/128585 */
/* { dg-do run } */

/* The PR110293 folds of x ==/!= (T)(x ==/!= C) for a signed one-bit
   bitfield x.  The conversion of true to that type gives -1.  The extra
   variables keep the front end from folding to BIT_FIELD_REFs.  */

struct s1
{
  int s : 1;
};

__attribute__((noipa)) int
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

__attribute__((noipa)) int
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

int
main ()
{
  if (f1 ((struct s1){-1}) != 0 || f1 ((struct s1){0}) != 0)
    __builtin_abort ();
  if (f2 ((struct s1){-1}) != 1 || f2 ((struct s1){0}) != 1)
    __builtin_abort ();
}
