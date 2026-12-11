/* PR middle-end/79619 */
/* With -fno-delete-null-pointer-checks, as the Linux kernel uses, a 0
   already points to nonlocal memory, so a __seg_gs pointer converted from
   an integer keeps the points-to set of the integer: q, converted from the
   result of strcmp, points to nothing, and the store of &local through it
   is not seen.  A load through a null __seg_gs pointer, or an address
   computed from one, must still point to anything, so that the store of 2
   through p may change local.  */
/* { dg-do compile } */
/* { dg-options "-O1 -fno-delete-null-pointer-checks -fdump-tree-optimized" } */

struct s
{
  int *arr[8];
};

int
load_member (const char *s, int i)
{
  int local = 1;
  int * __seg_gs *q
    = (int * __seg_gs *) (__INTPTR_TYPE__) __builtin_strcmp ("a", s);
  *q = &local;
  int *p = ((struct s __seg_gs *) 0)->arr[i];
  *p = 2;
  return local;
}

int
member_address (const char *s, int i, int c)
{
  int local = 1;
  int * __seg_gs *q
    = (int * __seg_gs *) (__INTPTR_TYPE__) __builtin_strcmp ("a", s);
  *q = &local;
  struct s __seg_gs *sp = 0;
  int * __seg_gs *a = &sp->arr[i];
  if (c)
    a++;
  int *p = *a;
  *p = 2;
  return local;
}

/* { dg-final { scan-tree-dump-not "return 1;" "optimized" } } */
