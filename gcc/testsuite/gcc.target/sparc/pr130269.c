/* PR tree-optimization/130269 */
/* { dg-do run } */
/* { dg-require-effective-target ultrasparc_hw } */
/* { dg-options "-O2 -mcpu=ultrasparc -mvis" } */

typedef int V __attribute__((vector_size (8)));
typedef float F __attribute__((vector_size (8)));

__attribute__((noipa)) V
foo (V a, V b, F f, F g)
{
  return (a > b) & (V) (f > g);
}

__attribute__((noipa)) V
bar (V a, V b, F f, F g)
{
  return (a > b) | (V) (f > g);
}

__attribute__((noipa)) V
baz (V a, V b, F f, F g)
{
  return (a > b) ^ (V) (f > g);
}

int
main (void)
{
  V a = { 9, 9 }, b = { 5, 5 };
  F f = { 9, 1 }, g = { 5, 5 };
  V r;

  r = foo (a, b, f, g);
  if (r[0] != -1 || r[1] != 0)
    __builtin_abort ();
  r = bar (b, a, f, g);
  if (r[0] != -1 || r[1] != 0)
    __builtin_abort ();
  r = baz (a, b, f, g);
  if (r[0] != 0 || r[1] != -1)
    __builtin_abort ();
  return 0;
}
