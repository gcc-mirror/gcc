/* PR tree-optimization/129081 */
/* { dg-do compile { target bitint } } */
/* { dg-options "-O1" } */

#if __BITINT_MAXWIDTH__ >= 200
#define N 200
#else
#define N 64
#endif

_BitInt(N)
foo (unsigned b, _BitInt(N) c)
{
  while (1)
    {
      unsigned _BitInt(N) d = b ? c : 0;
      c = d ? __builtin_clzg (d) : 1;
    }
}
