/* Check that SRA preserves signaling NaNs copied in between aggregates with
   the default ia32 floating point math, whichever that is.  */
/* { dg-do run } */
/* { dg-require-effective-target ia32 } */
/* { dg-options "-O2" } */

struct F { float a, b, c, d; };
struct D { double a, b; };

volatile float g;

__attribute__((noipa)) void
copy_f (struct F *dst, const struct F *src, int c)
{
  struct F s = *src;
  if (c)
    s.a = g;
  g = s.b;
  *dst = s;
}

__attribute__((noipa)) void
copy_d (struct D *dst, const struct D *src)
{
  struct D s = *src;
  *dst = s;
}

int
main ()
{
  union { struct F s; unsigned int i[4]; } fsrc, fdst;
  union { struct D s; unsigned long long l[2]; } dsrc, ddst;

  for (int i = 0; i < 4; i++)
    fsrc.i[i] = 0x7fa00000u;
  for (int i = 0; i < 2; i++)
    dsrc.l[i] = 0x7ff4000000000000ull;

  copy_f (&fdst.s, &fsrc.s, 0);
  if (__builtin_memcmp (&fdst, &fsrc, sizeof fsrc) != 0)
    __builtin_abort ();
  copy_d (&ddst.s, &dsrc.s);
  if (__builtin_memcmp (&ddst, &dsrc, sizeof dsrc) != 0)
    __builtin_abort ();
  return 0;
}
