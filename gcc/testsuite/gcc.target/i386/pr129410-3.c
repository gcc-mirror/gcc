/* PR target/129410 */
/* { dg-do run { target ia32 } } */
/* { dg-require-effective-target supports_stack_clash_protection } */
/* { dg-options "-O2 -fstack-clash-protection" } */

__attribute__((noipa)) void
g (char *p, int a, int b, int c)
{
  p[0] = a + b + c;
}

__attribute__((noipa)) int
f (int x)
{
  __attribute__((noipa, regparm(3))) int
  h (int a, int b, int c)
  {
    char buf[200000];
    g (buf, a, b, c);
    return x + buf[0];
  }

  return h (1, 2, 3);
}

int
main (void)
{
  if (f (36) != 42)
    __builtin_abort ();

  return 0;
}
