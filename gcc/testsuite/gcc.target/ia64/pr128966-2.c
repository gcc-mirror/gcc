/* PR target/128966 */
/* { dg-do run } */
/* { dg-options "-O2" } */

/* Reading an __fpreg through a long double union member reinterprets the
   stf.spill register image as the ldfe memory format.  The value returned
   by make must not be reused as XFmode in its FR register, which would
   lose the sign: the two formats keep it in different bits.  */

typedef union { long double ld; __fpreg r; unsigned char b[16]; } U;

__attribute__((noipa)) __fpreg
make (const unsigned char *bytes)
{
  __fpreg r;
  __builtin_memcpy (&r, bytes, sizeof r);
  return r;
}

__attribute__((noipa)) long double
rf_to_ld (const unsigned char *bytes)
{
  U u;
  u.r = make (bytes);
  return u.ld;
}

int
main (void)
{
  U u;
  __builtin_memset (&u, 0, sizeof u);
  u.ld = -1.5L;
  if (rf_to_ld (u.b) != -1.5L)
    __builtin_abort ();
  return 0;
}
