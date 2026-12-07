/* PR target/129052 */
/* { dg-do compile { target { ! ia32 } } } */
/* { dg-require-effective-target fpic } */
/* { dg-require-effective-target tls_native } */
/* { dg-options "-O2 -fPIC -mtls-dialect=gnu -ffixed-r10 -fdump-rtl-x86_cse" } */

struct big { long x[8]; };
__thread long t;

/* The VLA and the over-aligned local need DRAP (r10).  Since r10 is
   fixed, cse reads S through r10 in both arms, so there is no place for
   a single TLS call.  */

long
f (struct big s, int k)
{
  long buf[8] __attribute__ ((aligned (64)));
  long vla[k + 1];
  asm volatile ("" : : "r" (buf), "r" (vla) : "memory");
  if (k)
    {
      t += s.x[1];
      return s.x[3];
    }
  t = s.x[2];
  return s.x[4];
}

/* { dg-final { scan-rtl-dump "No place for a single TLS call" "x86_cse" } } */
/* { dg-final { scan-assembler-times "call\[^\n\]*__tls_get_addr" 2 } } */
