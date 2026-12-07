/* PR target/129052 */
/* { dg-do compile { target { ! ia32 } } } */
/* { dg-require-effective-target fpic } */
/* { dg-require-effective-target tls_native } */
/* { dg-options "-O2 -fPIC -mtls-dialect=gnu" } */

__thread long t;
void g (long *);

/* R8 is live at the indirect jump.  */

void
f (long a, int b, int c)
{
  static void *tab[] = { &&l1, &&l2 };
  register long r8 asm ("r8") = a;
  asm volatile ("# def_r8" : "+r" (r8));
  if (b)
    asm volatile ("nop");
  goto *tab[c];
l1:
  asm volatile ("# use_r8_a" :: "r" (r8));
  g (&t);
  return;
l2:
  asm volatile ("# use_r8_b" :: "r" (r8));
  t = 0;
}

/* { dg-final { scan-assembler-not "# def_r8\n(\[^\n\]*\n)*?\[^\n\]*call\[^\n\]*__tls_get_addr(\[^\n\]*\n)*?\[^\n\]*# use_r8_(a|b)" } } */
/* { dg-final { scan-assembler-times "call\[^\n\]*__tls_get_addr" 1 } } */
