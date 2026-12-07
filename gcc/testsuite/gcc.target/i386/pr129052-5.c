/* PR target/129052 */
/* { dg-do compile { target { ! ia32 } } } */
/* { dg-require-effective-target fpic } */
/* { dg-require-effective-target tls_native } */
/* { dg-options "-O2 -fPIC -mtls-dialect=gnu" } */

__thread long t;
void g (long *);

/* The TLS call can't be placed after the loop, where r8 and r9 are
   live, nor inside the loop, where it would be executed on every
   iteration.  */

long
f (long a, long b, int c, int n)
{
  register long r9 asm ("r9") = a;
  register long r8 asm ("r8");
  long acc = 0, x;
  asm volatile ("# def_r9" : "+r" (r9));
  do
    {
      asm volatile ("# loop_start\n\tmov %1, %0" : "=r" (x) : "r" (r9));
      acc += x;
      r9 = acc;
      asm volatile ("# loop_end" : "+r" (r9));
    }
  while (--n > 0);
  r8 = b;
  asm volatile ("# def_r8" : "+r" (r8));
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
  return acc;
}

/* { dg-final { scan-assembler-not "# loop_start\n(\[^\n\]*\n)*?\[^\n\]*call\[^\n\]*__tls_get_addr(\[^\n\]*\n)*?\[^\n\]*# loop_end" } } */
/* { dg-final { scan-assembler-not "# def_r8\n(\[^\n\]*\n)*?\[^\n\]*call\[^\n\]*__tls_get_addr(\[^\n\]*\n)*?\[^\n\]*# use_r8_(a|b)" } } */
/* { dg-final { scan-assembler-times "call\[^\n\]*__tls_get_addr" 1 } } */
