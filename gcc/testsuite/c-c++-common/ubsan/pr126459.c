/* { dg-do run } */
/* { dg-require-effective-target int32 } */
/* { dg-options "-fsanitize=signed-integer-overflow" } */

__attribute__((noipa)) int
foo (int x)
{
  return x != __INT_MAX__ - 3 ? x + 5 : -__INT_MAX__;
}

int
main ()
{
  foo (__INT_MAX__);
  return 0;
}

/* { dg-output "signed integer overflow: 2147483647 \\+ 5 cannot be represented in type 'int'" } */
