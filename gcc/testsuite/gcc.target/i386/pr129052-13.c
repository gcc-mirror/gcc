/* PR target/129052 */
/* { dg-do compile { target { ! ia32 } } } */
/* { dg-require-effective-target fpic } */
/* { dg-require-effective-target tls_native } */
/* { dg-options "-O2 -fPIC -mtls-dialect=gnu -ffixed-r8" } */

__thread int t = 10;
void g (int *);

/* E arrives in %r8 even with -ffixed-r8, and nothing else uses %r8.  It
   must be read before the TLS call.  */

long
f (long a, long b, long c, long d, long e)
{
  if (a > 3)
    g (&t);
  else
    t = (int) a;
  return e * 2 + t;
}

/* { dg-final { scan-assembler-not "call\[^\n\]*__tls_get_addr(\[^\n\]*\n)*?\[^\n\]*%r8" } } */
/* { dg-final { scan-assembler-times "call\[^\n\]*__tls_get_addr" 1 } } */
