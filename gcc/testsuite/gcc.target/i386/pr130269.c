/* PR tree-optimization/130269 */
/* { dg-do compile } */
/* { dg-options "-O2 -mavx512fp16 -mavx512vl" } */

typedef short V __attribute__((vector_size (8)));
typedef _Float16 F __attribute__((vector_size (8)));

V
foo (V a, V b, F f, F g)
{
  return (a > b) & (V) (f > g);
}

V
bar (V a, V b, F f, F g)
{
  return (a > b) | (V) (f > g);
}

V
baz (V a, V b, F f, F g)
{
  return (a > b) ^ (V) (f > g);
}
