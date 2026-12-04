/* PR target/129259 */
/* { dg-do run } */
/* { dg-options "-O2" } */

#define ASM_GOTO(...)					\
  asm goto ("testl %[m], %[m]\n\tjne %l[L]"		\
	    : : __VA_ARGS__, [m] "r" (m) : "cc" : L)

/* Original testcase: one dead x87 input.  */
__attribute__((noipa)) long double
f1 (long double a, int m)
{
  ASM_GOTO ("f" (a));
  return 1.0L;
L:
  return 777.0L;
}

/* Two dead x87 inputs.  */
__attribute__((noipa)) long double
f2 (long double a, long double b, int m)
{
  ASM_GOTO ("f" (a), "f" (b));
  return 1.0L;
L:
  return 777.0L;
}

/* Input live on the fallthru path only: pop needed on the label edge.  */
__attribute__((noipa)) long double
f3 (long double a, int m)
{
  ASM_GOTO ("f" (a));
  return a + 1.0L;
L:
  return 777.0L;
}

/* Input live on both paths: no pop needed anywhere.  */
__attribute__((noipa)) long double
f4 (long double a, int m)
{
  ASM_GOTO ("f" (a));
  return a + 1.0L;
L:
  return a + 777.0L;
}

int
main (void)
{
  long double s1 = 0, s2 = 0, s3 = 0, s4 = 0;

  /* Repeat so that a leaked x87 stack slot overflows the 8-deep stack.  */
  for (int i = 0; i < 20; i++)
    {
      s1 += f1 (2.0L, 1) + f1 (2.0L, 0);
      s2 += f2 (2.0L, 3.0L, 1) + f2 (2.0L, 3.0L, 0);
      s3 += f3 (2.0L, 1) + f3 (2.0L, 0);
      s4 += f4 (2.0L, 1) + f4 (2.0L, 0);
    }
  if (s1 != 20 * 778.0L
      || s2 != 20 * 778.0L
      || s3 != 20 * 780.0L	/* 777 + (2 + 1) */
      || s4 != 20 * 782.0L)	/* (2 + 777) + (2 + 1) */
    __builtin_abort ();
  return 0;
}
