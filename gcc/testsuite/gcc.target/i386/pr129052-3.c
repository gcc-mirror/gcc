/* PR target/129052: x86_cse must not hang, nor place the TLS call between
   a register's definition and its use, when a register-asm variable is
   live across the conditional jump at the end of the entry block.  */
/* { dg-do compile { target { ! ia32 } } } */
/* { dg-require-effective-target fpic } */
/* { dg-require-effective-target tls_native } */
/* { dg-options "-O1 -fPIC -mtls-dialect=gnu -fdump-rtl-x86_cse" } */

__thread int t = 10;

long
f1 (int c)
{
  register long r9 asm ("r9");
  long y;
  asm volatile ("# def_r9 %0" : "+r" (r9));
  if (c)
    {
      asm volatile ("# use_r9_a %1\n\tmov %1, %0" : "=r" (y) : "r" (r9));
      return y * 1000 + t;
    }
  asm volatile ("# use_r9_b %1\n\tmov %1, %0" : "=r" (y) : "r" (r9));
  return y * 1000 + t + 1;
}

long
f2 (long b, int c)
{
  register long r9 asm ("r9");
  register long r8 asm ("r8") = b;
  long y;
  asm volatile ("# def_r8 %0" : "+r" (r8));
  asm volatile ("# last_r9 %0" :: "r" (r9));
  if (c)
    {
      asm volatile ("# use_r8_a %1\n\tmov %1, %0" : "=r" (y) : "r" (r8));
      return y * 1000 + t;
    }
  asm volatile ("# use_r8_b %1\n\tmov %1, %0" : "=r" (y) : "r" (r8));
  return y * 1000 + t + 1;
}

/* There is no valid place for a single TLS call in either function, so
   the original calls must be kept: two per function.  */
/* { dg-final { scan-rtl-dump-times "No place for a single TLS call" 2 "x86_cse" } } */
/* { dg-final { scan-assembler-times "call\[^\n\]*__tls_get_addr" 4 } } */
