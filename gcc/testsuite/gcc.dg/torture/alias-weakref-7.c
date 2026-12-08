/* PR rtl-optimization/128055 */
/* A store to a weakref to a symbol defined in another unit does not kill
   a store through a pointer into a larger weakref to it, or the other way
   round.  */
/* { dg-do run } */
/* { dg-require-weak "" } */
/* { dg-skip-if "" { "hppa*-*-hpux*" "*-*-aix*" "nvptx-*-*" } } */
/* { dg-additional-sources "alias-weakref-7b.c" } */

static long first __attribute__((weakref ("s")));
static long whole[2] __attribute__((weakref ("first")));

__attribute__((noipa)) long
f (int k)
{
  long *ptrs[2] = { &whole[1], &whole[1] };
  long *p = ptrs[k];
  first = 1;
  *p = 3;
  return first;
}

__attribute__((noipa)) long
g (int k)
{
  long *ptrs[2] = { &whole[1], &whole[1] };
  long *p = ptrs[k];
  *p = 4;
  first = 2;
  return whole[1];
}

int
main (void)
{
  if (f (0) != 1 || first != 1 || whole[1] != 3)
    __builtin_abort ();
  if (g (0) != 4 || whole[0] != 2)
    __builtin_abort ();
  return 0;
}
