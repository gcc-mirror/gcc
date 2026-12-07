/* PR target/129052 */
/* { dg-do compile { target { ! ia32 } } } */
/* { dg-require-effective-target fpic } */
/* { dg-require-effective-target tls_native } */
/* { dg-options "-O2 -fPIC -mtls-dialect=gnu" } */

__thread int t = 10;

__attribute__((noipa)) void
g (int *p)
{
  *p += 100;
}

__attribute__((noipa)) void
h (long v)
{
  t += (int) v;
}

/* x86_cse must not place the __tls_get_addr call between the assignment
   of a local register variable and the inline asm that reads it. The call
   clobbers %r8 and %r9.  */

long
f (long a, long b, int c)
{
  register long r9 asm ("r9") = a;
  register long r8 asm ("r8");
  long x, y;

  __asm__ volatile ("# def_r9" : "+r" (r9));
  if (b == 7)
    __asm__ volatile ("nop" : "+r" (r9));
  r8 = b;
  __asm__ volatile ("# def_r8" : "+r" (r8));
  __asm__ volatile ("# use_r9\n\tmov %1, %0" : "=r" (x) : "r" (r9));
  __asm__ volatile ("# use_r8\n\tmov %1, %0" : "=r" (y) : "r" (r8));
  if (c > 3)
    g (&t);
  else
    {
      t *= 3;
      h (y);
    }
  return x * 1000 + y + t;
}

/* No TLS call between the r9 definition and its use.  */
/* { dg-final { scan-assembler-not "# def_r9\n(\[^\n\]*\n)*?\[^\n\]*call\[^\n\]*__tls_get_addr(\[^\n\]*\n)*?\[^\n\]*# use_r9" } } */
/* No TLS call between the r8 definition and its use.  */
/* { dg-final { scan-assembler-not "# def_r8\n(\[^\n\]*\n)*?\[^\n\]*call\[^\n\]*__tls_get_addr(\[^\n\]*\n)*?\[^\n\]*# use_r8" } } */
/* One call in h and a single merged call in f.  */
/* { dg-final { scan-assembler-times "call\[^\n\]*__tls_get_addr" 2 } } */
