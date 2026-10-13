/* Check that SRA preserves signaling NaNs in totally scalarized constant pool
   entries which are copied to aggregates in x87 modes.  */
/* { dg-do run } */
/* { dg-options "-O2 -mfpmath=387 -mno-sse --param sra-max-scalarization-size-Ospeed=4096 -fdump-tree-esra-details" } */

struct F { float a, b, c, d; };
struct G { struct F f[8]; };

#define N __builtin_nansf ("")
#define M __builtin_nansf ("1")
#define R4 { N, M, N, M }, { M, N, M, N }, { N, N, M, M }, { M, M, N, 1.0f }

volatile float g;

__attribute__((noipa)) void
init (struct G *dst, int c)
{
  struct G s = { { R4, R4 } };
  if (c)
    s.f[0].a = 2.0f;
  g = s.f[3].d;
  *dst = s;
}

static const struct G ref = { { R4, R4 } };

int
main ()
{
  struct G d;

  init (&d, 0);
  if (__builtin_memcmp (&d, &ref, sizeof d) != 0)
    __builtin_abort ();
  init (&d, 1);
  if (d.f[0].a != 2.0f
      || __builtin_memcmp (&d.f[0].b, &ref.f[0].b,
			   sizeof d - sizeof (float)) != 0)
    __builtin_abort ();
  return 0;
}

/* The initializer is only placed into the constant pool for ia32.  */
/* { dg-final { scan-tree-dump "Will attempt to totally scalarize \\*\\.LC\[0-9\]+" "esra" { target ia32 } } } */
/* { dg-final { scan-tree-dump-times "replacement for \\*\\.LC\[0-9\]+ offset: \[0-9\]+, size: 32  to a bitwise type" 32 "esra" { target ia32 } } } */
/* { dg-final { scan-tree-dump-times "replacement for s offset: \[0-9\]+, size: 32  to a bitwise type" 32 "esra" { target ia32 } } } */
/* { dg-final { scan-tree-dump-not "Not creating a replacement" "esra" } } */
