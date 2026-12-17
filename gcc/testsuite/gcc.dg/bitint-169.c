/* PR middle-end/129540 */
/* { dg-do run { target bitint } } */
/* { dg-options "-O2" } */

int n;

unsigned long long
foo (int r, int c)
{
#if __BITINT_MAXWIDTH__ >= 200
  _BitInt(200) a[r][c];
  for (int i = 0; i < r; i++)
    for (int j = 0; j < c; j++)
      a[i][j] = i + j;
  unsigned _BitInt(200) s = 0;
  for (int i = 0; i < n; i++)
    for (int j = 0; j < n; j++)
      s += __builtin_ctzg ((unsigned _BitInt(200)) a[i][j] | 1) + a[i][j] * j;
  return s;
#else
  return r + c - 1;
#endif
}

int
main ()
{
  n = 2;
  return foo (2, 2) != 3;
}
