/* PR target/129052 */
/* { dg-do compile { target { ! ia32 } } } */
/* { dg-require-effective-target fpic } */
/* { dg-require-effective-target tls_native } */
/* { dg-options "-O2 -fPIC -mtls-dialect=gnu -mavx -fcall-saved-xmm8" } */

typedef float v8sf __attribute__ ((vector_size (32)));

__thread int t = 10;
void g (int *);
void h (long);

/* With -fcall-saved-xmm8 the TLS call still clobbers the upper half of
   ymm8, so it must not be placed between the set of Y and its use.  */

v8sf
f (v8sf a, long b, int c)
{
  register long r9 asm ("r9") = b;
  register v8sf y asm ("xmm8");
  v8sf x;

  asm volatile ("# def_r9" : "+r" (r9));
  if (b == 7)
    asm volatile ("nop" : "+r" (r9));
  y = a;
  asm volatile ("# def_y" : "+x" (y));
  asm volatile ("# use_r9" :: "r" (r9));
  asm volatile ("# use_y\n\tvmovaps %1, %0" : "=x" (x) : "x" (y));
  if (c > 3)
    g (&t);
  else
    {
      t *= 3;
      h (b);
    }
  return x;
}

/* { dg-final { scan-assembler-not "# def_y\n(\[^\n\]*\n)*?\[^\n\]*call\[^\n\]*__tls_get_addr(\[^\n\]*\n)*?\[^\n\]*# use_y" } } */
/* { dg-final { scan-assembler-times "call\[^\n\]*__tls_get_addr" 1 } } */
