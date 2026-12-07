/* PR target/129052 */
/* { dg-do compile { target { ! ia32 } } } */
/* { dg-require-effective-target fpic } */
/* { dg-require-effective-target tls_native } */
/* { dg-options "-O2 -fPIC -mtls-dialect=gnu -march=x86-64-v3 -fexceptions -fnon-call-exceptions" } */

extern __thread int a;
double d;
int g, h;

static inline void
cl (int *q)
{
  h = *q;
}

/* rpad splits the block after the throwing conversion without updating
   the live registers.  The TLS call must not go at the start of the new
   block, where r8 and r9 are live.  */

void
f (int *p, long x, long y, int c)
{
  register long r8 asm ("r8") = x;
  register long r9 asm ("r9") = y;
  asm volatile ("# def_r8_r9" : "+r" (r8), "+r" (r9));
  {
    int z __attribute__ ((cleanup (cl))) = c;
    d = (double) *p;
  }
  asm volatile ("# use_r8" :: "r" (r8));
  if (c)
    {
      asm volatile ("# use_r9_a" :: "r" (r9));
      a = 1;
    }
  else
    {
      asm volatile ("# use_r9_b" :: "r" (r9));
      g = a;
    }
}

/* { dg-final { scan-assembler-not "# def_r8_r9\n(\[^\n\]*\n)*?\[^\n\]*call\[^\n\]*__tls_get_addr(\[^\n\]*\n)*?\[^\n\]*# use_r8" } } */
/* { dg-final { scan-assembler-times "call\[^\n\]*__tls_get_addr" 1 } } */
