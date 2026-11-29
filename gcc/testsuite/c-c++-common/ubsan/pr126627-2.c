/* { dg-do run } */
/* { dg-require-effective-target int32 } */
/* { dg-options "-fsanitize=signed-integer-overflow" } */

__attribute__((noipa)) int
foo (unsigned a, int *p)
{
  int s = a;
  *p = s;
  int n = -s;
  unsigned u = n;
  return (int) (a & u) < 0;
}

__attribute__((noipa)) unsigned
bar (unsigned a)
{
  return (unsigned) -(int) a;
}

int
main ()
{
  int x;
  foo (0x80000000U, &x);
  bar (0x80000000U);
  return 0;
}

/* { dg-output "negation of -2147483648 cannot be represented in type 'int'\[^\n\r]*(\n|\r\n|\r)" } */
/* { dg-output "\[^\n\r]*negation of -2147483648 cannot be represented in type 'int'" } */
