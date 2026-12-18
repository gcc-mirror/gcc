/* PR target/114621 */
/* { dg-do compile { target { ! ia32 } } } */
/* { dg-require-effective-target tls } */
/* { dg-require-effective-target pie } */
/* { dg-options "-O -fpie" } */

char a;
_Thread_local char b;

int
foo (void)
{
  return __builtin_memcmp (0x7ffffffff + &b, &a, 1);
}
