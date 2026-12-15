/* { dg-do compile } */
/* { dg-options "-O2 -mcmodel=small" } */

/* Stores must not have zero cost.  Otherwise late_combine treats the
   cost of the new store as unknown and rejects the change.  */

static int g;

/* The low part of the address of G should go into both the load and
   the store.  */

void
f1 (void (*fn) (void))
{
  for (int i = 0; i < 100; i++)
    {
      fn ();
      g++;
    }
}

/* The constant should be stored from the general register, without a
   move to an FP register.  */

void
f2 (double *x, long s, int n)
{
  for (int i = 0; i < n; i++)
    x[i * s] = 100.0;
}

/* { dg-final { scan-assembler-times {\tldr\tw[0-9]+, \[x[0-9]+, #:lo12:[^\]]+\]} 1 } } */
/* { dg-final { scan-assembler-times {\tstr\tw[0-9]+, \[x[0-9]+, #:lo12:[^\]]+\]} 1 } } */
/* { dg-final { scan-assembler-not {\tadd\tx[0-9]+, x[0-9]+, :lo12:} } } */
/* { dg-final { scan-assembler {\tstr\tx[0-9]+, \[x[0-9]+\]} } } */
/* { dg-final { scan-assembler-not {\tfmov\td[0-9]+, x[0-9]+} } } */
