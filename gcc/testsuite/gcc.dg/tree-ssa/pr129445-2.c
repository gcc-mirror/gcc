/* PR tree-optimization/129445 */
/* { dg-do compile } */
/* { dg-options "-O2 -fno-delete-null-pointer-checks -fdump-tree-optimized" } */

void foo (void);

struct s
{
  long pad;
  int *f;
};

int
store_pointer (void)
{
  int local = 1;
  *(int **) 0 = &local;
  foo ();
  return local;
}

int
store_member (void)
{
  int local = 1;
  ((struct s *) 0)->f = &local;
  foo ();
  return local;
}

/* { dg-final { scan-tree-dump-not "return 1;" "optimized" } } */
