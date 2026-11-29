/* PR tree-optimization/129090 */
/* { dg-do compile } */
/* { dg-options "-O2" } */

unsigned long
foo (unsigned long x, unsigned long y, unsigned long z, unsigned long w)
{
  for (int i = 0; i < 3; i++)
    {
      unsigned long o;
      bool c = __builtin_sub_overflow (y, z, &o);
      w += i;
      x -= o + c + w;
    }
  return x;
}
