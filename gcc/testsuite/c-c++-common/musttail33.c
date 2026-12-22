/* PR tree-optimization/129566 */
/* { dg-do compile { target musttail } } */
/* { dg-options "-O2" } */

long foo (int);

long
bar (int h)
{
  unsigned long l = 1;
  if (h)
    {
      for (int f = 0; f < h; f++)
	l = l * 3;
      return l;
    }
  [[gnu::musttail]] return foo (h);
}
