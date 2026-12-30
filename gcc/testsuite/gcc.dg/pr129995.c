/* PR tree-optimization/129995 */
/* { dg-do compile } */
/* { dg-options "-O2" } */

int e;

void
foo (float a[][8], int *b, int c, unsigned d)
{
  for (int i = 0; i < c; i++)
    {
      for (int j = 0; j < 8; j++)
	if (a[i][j] < 0)
	  e = j;
      b[i] = __builtin_ctz (d * 3);
    }
}
