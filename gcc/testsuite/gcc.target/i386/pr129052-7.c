/* PR target/129052 */
/* { dg-do compile { target { ! ia32 } } } */
/* { dg-require-effective-target fpic } */
/* { dg-require-effective-target tls_native } */
/* { dg-options "-O2 -fPIC -mtls-dialect=gnu -fdump-rtl-x86_cse" } */

__thread long t;
void g (long *);

/* An uninitialized register variable holds the incoming register value
   up to its uses, so there is no place for a single TLS call.  */

void
f1 (int c)
{
  register long rcx asm ("rcx");
  if (c)
    {
      asm volatile ("# use_a" :: "r" (rcx));
      g (&t);
    }
  else
    {
      asm volatile ("# use_b" :: "r" (rcx));
      t = 0;
    }
}

void
f2 (int c, int d)
{
  register long r8 asm ("r8");
  if (d)
    asm volatile ("nop");
  if (c)
    {
      asm volatile ("# use_a" :: "r" (r8));
      g (&t);
    }
  else
    {
      asm volatile ("# use_b" :: "r" (r8));
      t = 0;
    }
}

/* The original calls are kept: two per function.  */
/* { dg-final { scan-rtl-dump-times "No place for a single TLS call" 2 "x86_cse" } } */
/* { dg-final { scan-assembler-times "call\[^\n\]*__tls_get_addr" 4 } } */
