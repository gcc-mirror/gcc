/* { dg-do run } */
/* { dg-require-effective-target int32 } */
/* { dg-options "-fsanitize=signed-integer-overflow" } */

__attribute__((noipa)) int
foo (int a)
{
  return (a & -a) < 0;
}

__attribute__((noipa)) int
bar (int a)
{
  return (a & -a) >= 0;
}

int
main ()
{
  foo (-__INT_MAX__ - 1);
  bar (-__INT_MAX__ - 1);
  return 0;
}

/* { dg-output "negation of -2147483648 cannot be represented in type 'int'\[^\n\r]*(\n|\r\n|\r)" } */
/* { dg-output "\[^\n\r]*negation of -2147483648 cannot be represented in type 'int'" } */
