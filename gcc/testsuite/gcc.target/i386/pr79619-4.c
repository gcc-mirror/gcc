/* PR middle-end/79619 */
/* A store to a member of a null __seg_fs struct pointer is a real store
   to %fs:8, so foo may read local through it, and local = 1 must stay.  */
/* { dg-do compile } */
/* { dg-options "-O2 -fdump-tree-optimized" } */

void foo (void);

struct s
{
  long pad;
  int *f;
};

int
store_member (void)
{
  int local = 1;
  ((struct s __seg_fs *) 0)->f = &local;
  foo ();
  return local;
}

/* { dg-final { scan-tree-dump "local = 1;" "optimized" } } */
