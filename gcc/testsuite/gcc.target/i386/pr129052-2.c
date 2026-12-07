/* PR target/129052 */
/* { dg-do compile { target { ! ia32 } } } */
/* { dg-require-effective-target fpic } */
/* { dg-require-effective-target tls_native } */
/* { dg-options "-O2 -fPIC -mtls-dialect=gnu" } */

__thread int t;
void g (int *);

/* The register-asm variable r8 is set after an asm goto and is still
   live at the conditional jump.  The TLS call must not be placed
   between the r9 definition and the uses of r8.  */

void
f (long a, long b, int c)
{
  register long r9 asm ("r9") = a;
  register long r8 asm ("r8");
  asm volatile ("# def_r9" : "+r" (r9));
  asm goto ("" :::: out);
  r8 = b;
  asm volatile ("# use_r9" :: "r" (r9));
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
out:;
}

/* The call must not be between the r9 definition and any use of r8.  */
/* { dg-final { scan-assembler-not "# def_r9\n(\[^\n\]*\n)*?\[^\n\]*call\[^\n\]*__tls_get_addr(\[^\n\]*\n)*?\[^\n\]*# use_r8_(a|b)" } } */
/* The calls in both arms must be merged into one.  */
/* { dg-final { scan-assembler-times "call\[^\n\]*__tls_get_addr" 1 } } */
