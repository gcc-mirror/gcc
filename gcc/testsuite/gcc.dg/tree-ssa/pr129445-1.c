/* PR tree-optimization/129445 */
/* { dg-do compile } */
/* { dg-options "-O2 -fdump-tree-optimized" } */

void foo (void);

struct s
{
  long pad;
  int *f;
};

struct big
{
  int *f;
  char pad[64];
};

int
store_pointer (void)
{
  int local = 1;
  *(int **) 0x1000 = &local;
  foo ();
  return local;
}

int
store_member (void)
{
  int local = 1;
  ((struct s *) 0x1000)->f = &local;
  foo ();
  return local;
}

int
store_integer (void)
{
  int local = 1;
  *(volatile __UINTPTR_TYPE__ *) 0x1000 = (__UINTPTR_TYPE__) &local;
  foo ();
  return local;
}

int
store_aggregate (void)
{
  int local = 1;
  struct big tmp = { &local };
  *(struct big *) 0x1000 = tmp;
  foo ();
  return local;
}

/* { dg-final { scan-tree-dump-not "return 1;" "optimized" } } */
