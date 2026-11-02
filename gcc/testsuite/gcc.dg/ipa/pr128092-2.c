/* PR ipa/128092 */
/* { dg-do run } */
/* { dg-options "-O2" } */

static int __attribute__ ((noinline))
f (int x)
{
  return x;
}

static int __attribute__ ((noinline))
g (int x)
{
  return f (x < -1 ? x : -1);
}

int
main (void)
{
  if (g (-3) + g (-1) != -4)
    __builtin_abort ();
  return 0;
}
