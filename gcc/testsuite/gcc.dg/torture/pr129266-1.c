/* { dg-do compile } */
/* PR tree-optimization/129266 */


long f(unsigned c)
{
  long b = 1;
  unsigned d = 0;
  void *e[] = { &&l0, &&l1 };
top:
  if (d >= 4)
    goto out;
  d++;
  goto *e[c];               /* c is 0 or 1 */
l1:
  switch (d)
    {
    case 32:
    case 1:
      b = c;
      /* fall through */
    default:
      b = b ^ d;
    }
  goto out;
l0:
  c = 1;
  goto top;
out:
  return b;
}

int main(void)
{
  if (f(0) != 3 || f(1) != 0)
    __builtin_abort();
  return 0;
}
