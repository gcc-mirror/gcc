/* PR target/129052 */
/* { dg-do compile { target { ! ia32 } } } */
/* { dg-require-effective-target fpic } */
/* { dg-require-effective-target tls_native } */
/* { dg-options "-O2 -fPIC -mtls-dialect=gnu -fcall-saved-rdi" } */

__thread int t;

/* The TLS call sets %rdi even with -fcall-saved-rdi, so X must be read
   from %rdi before it.  */

long
f (long x)
{
  if (x & 1)
    asm volatile ("# A %0" :: "r" (&t));
  else
    asm volatile ("# B %0" :: "r" (&t));
  return x;
}

/* { dg-final { scan-assembler "movq\[ \t\]+%rdi, \[^\n\]*\n(\[^\n\]*\n)*?\[^\n\]*t@tlsgd" } } */
/* { dg-final { scan-assembler-times "call\[^\n\]*__tls_get_addr" 1 } } */
