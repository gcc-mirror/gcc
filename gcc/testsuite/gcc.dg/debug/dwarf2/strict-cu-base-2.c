/* { dg-do compile } */
/* { dg-require-named-sections "" } */
/* { dg-options "-O2 -gdwarf-2 -gstrict-dwarf -dA -ffunction-sections" } */

void ext (int);

__attribute__((noinline, cold)) int
f (int *p, int n)
{
  int s = 0;
  for (int i = 0; i < n; i++)
    {
      int v = p[i] * 5;
      ext (v);
      s += v;
    }
  return s;
}

int
g (int x)
{
  ext (x);
  return x + 1;
}

/* { dg-final { scan-assembler-times {[ \t]0[ \t]+[^\n]*DW_AT_low_pc} 1 } } */
