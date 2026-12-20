/* { dg-do run } */
/* { dg-options "-O2 -ffixed-v15" } */

extern void abort (void);

__attribute__((noipa)) void ext (void) {}

__attribute__((noipa)) void
f (double *p)
{
  double a = p[0] * p[0];
  ext ();
  p[1] = a;
}

int
main (void)
{
  double p[2] = { 2, 0 }, s;

  /* D15 is reserved and holds 1234 across the call.  */
  __asm__ volatile ("fmov d15, %d0" : : "w" (1234.0) : "v15");
  f (p);
  __asm__ volatile ("fmov %d0, d15" : "=w" (s));
  if (p[1] != 4 || s != 1234)
    abort ();
  return 0;
}
