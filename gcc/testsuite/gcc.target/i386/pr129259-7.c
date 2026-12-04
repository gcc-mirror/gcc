/* PR target/129259 */
/* asm goto with "st" clobbers: no x87 value involved, an input popped by
   the asm itself through the clobber, and a value live across the asm.  */
/* { dg-do run } */
/* { dg-options "-O2" } */

#define TEST "testl %[m], %[m]\n\tjne %l[L]"

/* Bare "st" clobber, no x87 value live across it.  */
__attribute__((noipa)) long double
h1 (int m)
{
  asm goto (TEST
	    : : [m] "r" (m) : "st", "cc" : L);
  return 1.0L;
L:
  return 777.0L;
}

/* The asm pops its own "t" input, which the "st" clobber describes, so
   no edge needs a pop.  */
__attribute__((noipa)) long double
h2 (long double a, int m)
{
  asm goto ("fstp %%st(0)\n\t" TEST
	    : : "t" (a), [m] "r" (m) : "st", "cc" : L);
  return 1.0L;
L:
  return 777.0L;
}

/* A value computed before the asm goto and used after it on both paths.  */
__attribute__((noipa)) long double
h3 (long double a, int m)
{
  long double b = a * 3.0L;
  asm goto (TEST
	    : : [m] "r" (m) : "st", "cc" : L);
  return b + 1.0L;
L:
  return b + 777.0L;
}

int
main (void)
{
  long double s1 = 0, s2 = 0, s3 = 0;

  /* Repeat so that a leaked x87 stack slot overflows the 8-deep stack.  */
  for (int i = 0; i < 20; i++)
    for (int m = 0; m < 2; m++)
      {
	s1 += h1 (m);
	s2 += h2 (2.0L, m);
	s3 += h3 (2.0L, m);
      }
  if (s1 != 20 * (1.0L + 777.0L)
      || s2 != 20 * (1.0L + 777.0L)
      || s3 != 20 * (7.0L + 783.0L))	/* (6 + 1) + (6 + 777) */
    __builtin_abort ();
  return 0;
}
