/* PR tree-optimization/127345 */
/* { dg-do run { target { bitint && int128 } } } */

_BitInt(7)
foo (_BitInt(7) a, _BitInt(7) b)
{
  _BitInt(7) r;
  return __builtin_add_overflow (a, b, &r) ? a : r;
}

_BitInt(4) t;
__int128 y;
static volatile int z = 0;

int
main ()
{
  _BitInt(9) x = z;
  for (int i = 0; i < 8; i++)
    x = (unsigned _BitInt(4)) z;
  for (int j = 0; j < 32; j++)
    y = foo (~x, t);
  if ((long long) (y >> 1) != -1)
    __builtin_abort ();
}
