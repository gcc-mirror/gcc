/* PR target/129052 */
/* { dg-do compile { target { ! ia32 } } } */
/* { dg-require-effective-target fpic } */
/* { dg-require-effective-target tls_native } */
/* { dg-options "-O2 -fPIC -mtls-dialect=gnu" } */

__thread long t;
void g (long *);

/* The assignment to r8 is duplicated into both arms of the first if,
   so no definition of r8 dominates the block with the conditional
   jump.  */

void
f (long a, long b, int c)
{
  register long r8 asm ("r8");
  if (b == 3)
    asm volatile ("nop");
  r8 = a;
  asm volatile ("# def_r8" : "+r" (r8));
  if (b == 8)
    asm volatile ("nop");
  if (c)
    {
      asm volatile ("# use_r8_a" :: "r" (r8));
      g (&t);
    }
  else
    {
      asm volatile ("# use_r8_b" :: "r" (r8));
      t = 0;
    }
}

/* { dg-final { scan-assembler-not "# def_r8\n(\[^\n\]*\n)*?\[^\n\]*call\[^\n\]*__tls_get_addr(\[^\n\]*\n)*?\[^\n\]*# use_r8_(a|b)" } } */
/* { dg-final { scan-assembler-times "call\[^\n\]*__tls_get_addr" 1 } } */
