/* Check that the late SRA pass, which runs after inlining, does not hold data
   copied in between aggregates in x87 registers either.  */
/* { dg-do run } */
/* { dg-options "-O2 -mfpmath=387 -mno-sse -fdisable-tree-esra -fdump-tree-sra-details" } */

struct F { float a, b, c, d; };

volatile float g;

static inline void
copy_out (struct F *dst, struct F s)
{
  struct F t = s;
  g = t.a;
  *dst = t;
}

__attribute__((noipa)) void
copy (struct F *dst, const struct F *src)
{
  struct F s = *src;
  copy_out (dst, s);
}

int
main ()
{
  union { struct F s; unsigned int i[4]; } src, dst;

  for (int i = 0; i < 4; i++)
    src.i[i] = 0x7fa00000u;
  copy (&dst.s, &src.s);
  if (__builtin_memcmp (&dst, &src, sizeof dst) != 0)
    __builtin_abort ();
  return 0;
}

/* { dg-final { scan-tree-dump-times "to a bitwise type" 4 "sra" } } */
/* { dg-final { scan-tree-dump-not "Not creating a replacement" "sra" } } */
