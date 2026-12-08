/* PR rtl-optimization/128055 */
/* A store to an alias smaller than its target does not kill a store
   through a pointer into the rest of the target, or the other way round.  */
/* { dg-do run } */
/* { dg-require-alias "" } */

static long arr[2] = { 5, 6 };
static long first __attribute__((alias ("arr")));
long *volatile sink;

__attribute__((noipa)) long
f (int k)
{
  long *ptrs[2] = { &arr[1], &arr[1] };
  long *p = ptrs[k];
  sink = &first;
  first = 1;
  *p = 3;
  return first;
}

__attribute__((noipa)) long
g (int k)
{
  long *ptrs[2] = { &arr[1], &arr[1] };
  long *p = ptrs[k];
  sink = &first;
  *p = 4;
  first = 2;
  return arr[1];
}

int
main (void)
{
  if (f (0) != 1 || arr[0] != 1 || arr[1] != 3)
    __builtin_abort ();
  if (g (0) != 4 || arr[0] != 2 || arr[1] != 4)
    __builtin_abort ();
  return 0;
}
