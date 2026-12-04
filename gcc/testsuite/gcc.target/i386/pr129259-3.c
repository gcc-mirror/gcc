/* PR target/129259 */
/* Label reachable from another block: the edge out of the asm goto block
   into L is critical, so compensation code needs an edge split.  */
/* { dg-do run } */
/* { dg-options "-O2" } */

__attribute__((noipa)) long double
f5 (long double a, int m, int n)
{
  if (n)
    goto L;
  asm goto ("testl %[m], %[m]\n\tjne %l[L]"
	    : : "f" (a), [m] "r" (m) : "cc" : L);
  return a + 1.0L;
L:
  return 777.0L;
}

/* Same, but the input is dead on every path.  */
__attribute__((noipa)) long double
f6 (long double a, int m, int n)
{
  if (n)
    goto L;
  asm goto ("testl %[m], %[m]\n\tjne %l[L]"
	    : : "f" (a), [m] "r" (m) : "cc" : L);
  return 1.0L;
L:
  return 777.0L;
}

int
main (void)
{
  long double s5 = 0, s6 = 0;
  for (int m = 0; m < 2; m++)
    for (int n = 0; n < 2; n++)
      for (int i = 0; i < 20; i++)
	{
	  s5 += f5 (2.0L, m, n);
	  s6 += f6 (2.0L, m, n);
	}
  /* Per (m,n) x 20: (m=0,n=0)=3, others 777.  */
  if (s5 != 20 * (3.0L + 3 * 777.0L)
      || s6 != 20 * (1.0L + 3 * 777.0L))
    __builtin_abort ();
  return 0;
}
