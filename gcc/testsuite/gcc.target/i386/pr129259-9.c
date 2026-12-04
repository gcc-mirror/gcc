/* PR target/129259 */
/* asm goto blocks with a single successor edge: every label is the fallthru
   block, or the fallthru path is unreachable.  The asm reads its x87 input
   (fsts), so a pop emitted before the asm would be visible.  */
/* { dg-do run } */
/* { dg-options "-O2" } */

/* Label is the fallthru block; dead x87 input.  */
__attribute__((noipa)) long double
t1 (long double a, float *p, int m)
{
  asm goto ("fsts %[o]\n\ttestl %[m], %[m]"
	    : [o] "=m" (*p) : "f" (a), [m] "r" (m) : "cc" : L);
L:
  return 1.0L;
}

/* Both labels are the fallthru block.  */
__attribute__((noipa)) long double
t2 (long double a, float *p, int m)
{
  asm goto ("fsts %[o]\n\ttestl %[m], %[m]"
	    : [o] "=m" (*p) : "f" (a), [m] "r" (m) : "cc" : L1, L2);
L1:
L2:
  return 1.0L;
}

/* Fallthru path unreachable: only the label edge remains.  */
__attribute__((noipa)) long double
t3 (long double a, float *p)
{
  asm goto ("fsts %[o]\n\tjmp %l[L]"
	    : [o] "=m" (*p) : "f" (a) : : L);
  __builtin_unreachable ();
L:
  return 777.0L;
}

/* Unused x87 output, label is the fallthru block.  */
__attribute__((noipa)) long double
t4 (int m)
{
  long double r;
  asm goto ("fldz\n\ttestl %[m], %[m]"
	    : "=t" (r) : [m] "r" (m) : "cc" : L);
L:
  return 1.0L;
}

int
main (void)
{
  long double s = 0;
  float f;

  /* Repeat so that a leaked x87 stack slot overflows the 8-deep stack.  */
  for (int i = 0; i < 20; i++)
    {
      f = 0;
      s += t1 (2.0L, &f, i & 1);
      if (f != 2.0f)
	__builtin_abort ();
      f = 0;
      s += t2 (3.0L, &f, i & 1);
      if (f != 3.0f)
	__builtin_abort ();
      f = 0;
      s += t3 (4.0L, &f);
      if (f != 4.0f)
	__builtin_abort ();
      s += t4 (i & 1);
    }
  if (s != 20 * (1.0L + 1.0L + 777.0L + 1.0L))
    __builtin_abort ();
  return 0;
}
