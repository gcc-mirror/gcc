/* PR target/129259 */
/* asm goto with the more unusual x87 operand shapes: several outputs, tied
   inputs, inputs popped through a clobber, and outputs that are live on
   only one of the paths.  */
/* { dg-do run } */
/* { dg-options "-O2" } */

#define TAIL "\n\ttestl %[m], %[m]\n\tjne %l[L]"

/* fsincos: one tied input, two outputs.  Both outputs live on the fallthru
   path only, so both are popped on the label edge.  */
__attribute__((noipa)) long double
g1 (long double x, int m)
{
  long double c, s;
  asm goto ("fsincos" TAIL
	    : "=t" (c), "=u" (s) : "0" (x), [m] "r" (m) : "cc" : L);
  return c + 10.0L * s;
L:
  return 777.0L;
}

/* Same, with only one of the two outputs used.  */
__attribute__((noipa)) long double
g2 (long double x, int m)
{
  long double c, s;
  asm goto ("fsincos" TAIL
	    : "=t" (c), "=u" (s) : "0" (x), [m] "r" (m) : "cc" : L);
  return s + 2.0L;
L:
  return 777.0L;
}

/* fpatan: one output, two inputs; st(1) is popped by the insn itself and
   described with a clobber.  */
__attribute__((noipa)) long double
g3 (long double x, long double y, int m)
{
  long double r;
  asm goto ("fpatan" TAIL
	    : "=t" (r) : "0" (x), "u" (y), [m] "r" (m) : "st(1)", "cc" : L);
  return r + 5.0L;
L:
  return 777.0L;
}

/* fprem: one output, two inputs, nothing popped by the insn, so the
   untied "u" input is dead on both paths and must be popped on each.  */
__attribute__((noipa)) long double
g4 (long double x, long double y, int m)
{
  long double r;
  asm goto ("fprem" TAIL
	    : "=t" (r) : "0" (x), "u" (y), [m] "r" (m) : "cc" : L);
  return r;
L:
  return 777.0L;
}

/* Output live on both paths: no pops needed.  */
__attribute__((noipa)) long double
g5 (long double a, int m)
{
  long double r;
  asm goto ("fchs" TAIL
	    : "=t" (r) : "0" (a), [m] "r" (m) : "cc" : L);
  return r;
L:
  return r * 2.0L;
}

int
main (void)
{
  long double s1 = 0, s2 = 0, s3 = 0, s4 = 0, s5 = 0;

  /* Repeat so that a leaked x87 stack slot overflows the 8-deep stack.  */
  for (int i = 0; i < 20; i++)
    for (int m = 0; m < 2; m++)
      {
	s1 += g1 (0.0L, m);
	s2 += g2 (0.0L, m);
	s3 += g3 (1.0L, 0.0L, m);
	s4 += g4 (7.0L, 4.0L, m);
	s5 += g5 (2.0L, m);
      }
  if (s1 != 20 * (1.0L + 777.0L)	/* cos 0 + 10 * sin 0 */
      || s2 != 20 * (2.0L + 777.0L)	/* sin 0 + 2 */
      || s3 != 20 * (5.0L + 777.0L)	/* atan2 (0, 1) + 5 */
      || s4 != 20 * (3.0L + 777.0L)	/* 7 rem 4 */
      || s5 != 20 * (-2.0L - 4.0L))	/* fchs: -2, then -2 * 2 */
    __builtin_abort ();
  return 0;
}
