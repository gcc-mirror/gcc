/* PR target/129259 */
/* Unused x87 output of an asm goto.  The asm pushes a value on every path,
   so reg-stack must pop it on both the fallthru and the label edge.  */
/* { dg-do run } */
/* { dg-options "-O2" } */

__attribute__((noipa)) long double
f7 (int m)
{
  long double r;
  asm goto ("fldz\n\ttestl %[m], %[m]\n\tjne %l[L]"
	    : "=t" (r) : [m] "r" (m) : "cc" : L);
  return 1.0L;
L:
  return 777.0L;
}

int
main (void)
{
  long double s = 0;
  for (int i = 0; i < 20; i++)
    s += f7 (1) + f7 (0);
  if (s != 20 * 778.0L)
    __builtin_abort ();
  return 0;
}
