/* { dg-do compile } */
/* { dg-options "-O2" } */

/* The comparison of a value that is not computed by an arithmetic
   instruction should not be changed to a sign test, so that SETG can
   use the flags of the preceding comparison with zero.  */

extern int bar (void);

int
foo (signed char *p)
{
  if (*p == 0)
    return bar ();
  return *p > 0 ? 23 : 22;
}

/* { dg-final { scan-assembler "\tset(?:zu)?g\t" } } */
