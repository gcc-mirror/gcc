/* { dg-do compile } */
/* { dg-options "-O2" } */

/* The divisibility test reaches do_jump as an SSA name that is an operand
   of the IOR.  It is still done with a multiplication.  */

void g (void);

void
f (unsigned i, int a)
{
  if ((i % 3 == 0) | (a <= 5))
    g ();
}

/* { dg-final { scan-assembler "-1431655765" } } */
/* { dg-final { scan-assembler-not "\tdivl?\t" } } */
