/* { dg-do compile { target { { i?86-*-* x86_64-*-* } && lp64 } } } */
/* { dg-options "-O2 -gdwarf-5 -gno-variable-location-views -dA" } */

void ext (int);

int
f (int a)
{
  int b = a + 1;
  int c = a + 1;
  ext (0);
  ext (1);
  return 0;
}

int
g (int a, int b)
{
  int c = a + 1;
  int d = b + 1;
  ext (0);
  ext (1);
  return 0;
}

/* { dg-final { scan-assembler-times {\.LLST[0-9]+:} 6 } } */
