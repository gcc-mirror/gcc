/* A pointer to X compares equal to the address of an alias of X.  */
/* { dg-do run } */
/* { dg-require-alias "" } */

int x = 1, z = 2;
extern int y2 __attribute__((alias ("y")));
extern int y __attribute__((alias ("x")));

__attribute__((noipa)) int
c (void)
{
  return 1;
}

__attribute__((noinline)) int
f (int k)
{
  int *p = k ? &x : &z;
  return p == &y;
}

__attribute__((noinline)) int
g (int k)
{
  int *p = k ? &x : &z;
  return p == &y2;
}

__attribute__((noinline)) int
h (int k)
{
  int *p = k ? &y : &z;
  return p == &y2;
}

int
main (void)
{
  if (f (c ()) != 1 || g (c ()) != 1 || h (c ()) != 1)
    __builtin_abort ();
  return 0;
}
