/* PR target/129410 */
/* { dg-do run { target { ! ia32 } } } */
/* { dg-require-effective-target supports_stack_clash_protection } */
/* { dg-require-effective-target split_stack } */
/* { dg-options "-O2 -fstack-clash-protection -fsplit-stack" } */

#include <stdarg.h>

__attribute__((noipa)) void
g (char *p)
{
  p[0] = 1;
}

__attribute__((noipa)) int
f (int n, ...)
{
  char buf[200000];
  va_list ap;
  int i, sum = 0;

  g (buf);

  va_start (ap, n);
  for (i = 0; i < n; i++)
    sum += va_arg (ap, int);
  va_end (ap);

  return sum + buf[0];
}

int
main (void)
{
  if (f (10, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10) != 56)
    __builtin_abort ();

  return 0;
}
