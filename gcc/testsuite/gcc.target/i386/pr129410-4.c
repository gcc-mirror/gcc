/* PR target/129410 */
/* { dg-do run { target { ! ia32 } } } */
/* { dg-require-effective-target supports_stack_clash_protection } */
/* { dg-options "-O2 -fstack-clash-protection -mforce-drap" } */

__attribute__((noipa)) void
g (char *p, int *q)
{
  p[0] = 1;
  q[0] = 2;
}

__attribute__((noipa, preserve_none)) int
f (int a1, int a2, int a3, int a4, int a5, int a6, int a7, int a8)
{
  char buf[200000];
  int x __attribute__((aligned (64)));

  g (buf, &x);
  return a7 + a8 + buf[0] + x;
}

int
main (void)
{
  if (f (1, 2, 3, 4, 5, 6, 7, 8) != 18)
    __builtin_abort ();

  return 0;
}
