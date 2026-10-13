/* Check that SRA does not hold data copied in between aggregates in x87
   registers, which would quieten signaling NaNs.  */
/* { dg-do run } */
/* { dg-options "-O2 -mfpmath=387 -mno-sse -fdump-tree-esra-details" } */

struct F { float a, b, c, d; };
struct D { double a, b; };

__attribute__((noipa)) void
copy_f (struct F *dst, const struct F *src)
{
  struct F sf = *src;
  *dst = sf;
}

__attribute__((noipa)) void
copy_d (struct D *dst, const struct D *src)
{
  struct D sd = *src;
  *dst = sd;
}

volatile float g;

/* SU.A is also read as a float here.  */

__attribute__((noipa)) void
copy_and_use_f (struct F *dst, const struct F *src)
{
  struct F su = *src;
  g = su.a;
  *dst = su;
}

static void
check (const void *p, const void *q, int n)
{
  if (__builtin_memcmp (p, q, n) != 0)
    __builtin_abort ();
}

int
main ()
{
  union { struct F s; unsigned int i[4]; } fsrc, fdst;
  union { struct D s; unsigned long long l[2]; } dsrc, ddst;

  for (int i = 0; i < 4; i++)
    fsrc.i[i] = 0x7f800001u;
  for (int i = 0; i < 2; i++)
    dsrc.l[i] = 0x7ff0000000000001ull;

  copy_f (&fdst.s, &fsrc.s);
  check (&fdst, &fsrc, sizeof fsrc);
  copy_d (&ddst.s, &dsrc.s);
  check (&ddst, &dsrc, sizeof dsrc);
  copy_and_use_f (&fdst.s, &fsrc.s);
  check (&fdst, &fsrc, sizeof fsrc);
  return 0;
}

/* { dg-final { scan-tree-dump-times "replacement for sf offset: \[0-9\]+, size: 32  to a bitwise type" 4 "esra" } } */
/* { dg-final { scan-tree-dump-times "replacement for sd offset: \[0-9\]+, size: 64  to a bitwise type" 2 "esra" } } */
/* { dg-final { scan-tree-dump-times "replacement for su offset: \[0-9\]+, size: 32  to a bitwise type" 4 "esra" } } */
/* { dg-final { scan-tree-dump-not "Not creating a replacement" "esra" } } */
