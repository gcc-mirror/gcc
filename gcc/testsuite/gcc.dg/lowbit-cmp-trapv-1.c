/* PR tree-optimization/126626 */
/* { dg-do run } */
/* { dg-options "-ftrapv -O2" } */
/* { dg-require-effective-target trapping } */
/* { dg-shouldfail "trapv" } */

/* Negating INT_MIN must still trap with -ftrapv, so (x & -x) == CST must
   not be folded into a comparison that no longer negates x.  With
   dg-shouldfail any trap or non-zero exit status counts as a pass, so every
   other way out of main has to exit with 0.  */

#define INT_MIN (-__INT_MAX__ - 1)

__attribute__((noipa)) int
f (int x)
{
  return (x & -x) == INT_MIN;
}

__attribute__((noipa)) int
g (int x)
{
  return (x & -x) != 8;
}

__attribute__((noipa)) int
h (int x)
{
  return (x & -x) == 0;
}

int
main ()
{
  /* These do not overflow.  */
  if (!g (1) || g (8) || !h (0) || h (3))
    return 0;
  /* This one has to trap.  */
  f (INT_MIN);
  return 0;
}
