/* PR middle-end/129165 */
/* { dg-do run } */

[[gnu::noipa]] unsigned long long
foo (unsigned a)
{
  return (unsigned long long) (unsigned) (0ULL > (unsigned long long) (signed char) a ? 128U : 0);
}

int
main ()
{
  if (foo (128U))
    __builtin_abort ();
}
