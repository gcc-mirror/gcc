/* PR tree-optimization/129474 */
/* { dg-do run { target bitint } } */
/* { dg-options "-O3" } */

typedef unsigned _BitInt(13) U;
U x[8], y[8];

[[gnu::noipa]] void
foo (void)
{
  for (int i = 0; i < 8; i++)
    {
      U t = y[i];
      U s = t + 8190uwb;
      x[i] = t >= (U) 2 ? 8191uwb : s;
    }
}

int
main ()
{
  for (int i = 0; i < 8; i++)
    y[i] = 100uwb;
  foo ();
  for (int i = 0; i < 8; i++)
    if (x[i] != 8191uwb)
      __builtin_abort ();
}
