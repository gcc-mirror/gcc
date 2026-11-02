/* PR ipa/128092 */
/* { dg-do run } */
/* { dg-options "-O2" } */

static unsigned __attribute__ ((noinline))
f (unsigned x)
{
  return x;
}

static unsigned __attribute__ ((noinline))
g (int x)
{
  return f (x > 0 ? x : 0);
}

int
main (void)
{
  if (g (1) + g (0) != 1)
    __builtin_abort ();
  return 0;
}
