/* PR middle-end/79619 */
/* &local is stored through a null __seg_gs pointer taken from a vector
   register, so it may be read back through %gs:0, and the store of 2
   through q may change local.  */
/* { dg-do compile } */
/* { dg-options "-O2 -fdump-tree-optimized" } */

typedef long v2di __attribute__ ((vector_size (16)));

union u
{
  v2di v;
  int * __seg_gs *p[2];
};

int
store_and_reload (int i)
{
  int local = 1;
  v2di buf[2];
  long *lp = (long *) buf;
  for (unsigned k = 0; k < sizeof buf / sizeof (long); k++)
    lp[k] = 0;
  union u x;
  x.v = buf[i & 1];
  *x.p[1] = &local;
  int *q = *(int * __seg_gs *) 0;
  *q = 2;
  return local;
}

/* { dg-final { scan-tree-dump-not "return 1;" "optimized" } } */
