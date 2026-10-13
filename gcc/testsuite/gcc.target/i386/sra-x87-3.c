/* Check that SRA preserves bits of data copied in between aggregates in x87
   modes when parts of the aggregates are also accessed directly as scalars,
   which then view-convert the bitwise replacements.  */
/* { dg-do run } */
/* { dg-require-effective-target ia32 } */
/* { dg-options "-O2 -mfpmath=387 -mno-sse -fdump-tree-esra-details" } */

struct F { float a, b, c, d; };
struct C { _Complex float c; float x; };

volatile float vg;
float gm;

__attribute__((noipa)) float
id (float x)
{
  return x;
}

__attribute__((noipa)) void
sink (float x)
{
  gm = x;
}

/* Scalar read stored to a volatile.  */
__attribute__((noipa)) void
rd_vol (struct F *dst, const struct F *src)
{
  struct F s1 = *src;
  vg = s1.a;
  *dst = s1;
}

/* Scalar read stored to memory.  */
__attribute__((noipa)) void
rd_mem (struct F *dst, float *p, const struct F *src)
{
  struct F s2 = *src;
  *p = s2.b;
  *dst = s2;
}

/* Scalar write loaded from memory.  */
__attribute__((noipa)) void
wr_mem (struct F *dst, const float *p, const struct F *src)
{
  struct F s3 = *src;
  s3.c = *p;
  *dst = s3;
}

/* Scalar read passed as an argument.  */
__attribute__((noipa)) void
rd_arg (struct F *dst, const struct F *src)
{
  struct F s4 = *src;
  sink (s4.a);
  *dst = s4;
}

/* Scalar read returned.  */
__attribute__((noipa)) float
rd_ret (struct F *dst, const struct F *src)
{
  struct F s5 = *src;
  *dst = s5;
  return s5.d;
}

/* Scalar write from the return value of a call.  */
__attribute__((noipa)) void
wr_call (struct F *dst, const struct F *src, float x)
{
  struct F s6 = *src;
  s6.a = id (x);
  *dst = s6;
}

/* Conditional read-modify-write.  */
__attribute__((noipa)) void
rmw (struct F *dst, const struct F *src, int c)
{
  struct F s7 = *src;
  if (c)
    s7.a += 1.0f;
  *dst = s7;
}

/* Inputs and outputs of asm statements.  */
__attribute__((noipa)) void
rd_asm (struct F *dst, const struct F *src)
{
  struct F s8 = *src;
  __asm__ volatile ("" : : "m" (s8.b));
  __asm__ volatile ("" : "+m" (s8.c));
  *dst = s8;
}

/* Partial accesses to a complex number.  */
__attribute__((noipa)) void
cplx (struct C *dst, const struct C *src, int c)
{
  struct C s9 = *src;
  gm = __real__ s9.c;
  if (c)
    __imag__ s9.c = 2.0f;
  *dst = s9;
}

/* Scalar reads and writes in a loop.  */
__attribute__((noipa)) void
loop (struct F *dst, const struct F *src, int n)
{
  struct F s10 = *src;
  for (int i = 0; i < n; i++)
    s10.a = s10.a * 2.0f + s10.b;
  *dst = s10;
}

/* The bits are copied through S11, which gets a bitwise replacement, while
   T11 is only read as a float.  */
__attribute__((noipa)) void
mixed (struct F *dst, const struct F *src)
{
  struct F s11 = *src;
  struct F t11 = s11;
  vg = t11.a;
  *dst = s11;
}

#define SNAN 0x7fa00000u

static void
check (const unsigned int *p, int n)
{
  for (int i = 0; i < n; i++)
    if (p[i] != SNAN)
      __builtin_abort ();
}

int
main ()
{
  union { struct F s; struct C c; unsigned int i[4]; } src, dst;
  union { float f; unsigned int i; } u;

  for (int i = 0; i < 4; i++)
    src.i[i] = SNAN;

  rd_vol (&dst.s, &src.s);
  check (dst.i, 4);
  rd_mem (&dst.s, &u.f, &src.s);
  check (dst.i, 4);
  u.f = 1.0f;
  wr_mem (&dst.s, &u.f, &src.s);
  if (dst.s.c != 1.0f)
    __builtin_abort ();
  dst.i[2] = SNAN;
  check (dst.i, 4);
  rd_arg (&dst.s, &src.s);
  check (dst.i, 4);
  rd_ret (&dst.s, &src.s);
  check (dst.i, 4);
  wr_call (&dst.s, &src.s, 3.0f);
  if (dst.s.a != 3.0f)
    __builtin_abort ();
  dst.i[0] = SNAN;
  check (dst.i, 4);
  rmw (&dst.s, &src.s, 0);
  check (dst.i, 4);
  rd_asm (&dst.s, &src.s);
  check (dst.i, 4);
  cplx (&dst.c, &src.c, 0);
  check (dst.i, 3);
  cplx (&dst.c, &src.c, 1);
  if (__imag__ dst.c.c != 2.0f)
    __builtin_abort ();
  dst.i[1] = SNAN;
  check (dst.i, 3);
  loop (&dst.s, &src.s, 0);
  check (dst.i, 4);
  mixed (&dst.s, &src.s);
  check (dst.i, 4);
  return 0;
}

/* { dg-final { scan-tree-dump-times "replacement for s1 offset: \[0-9\]+, size: 32  to a bitwise type" 4 "esra" } } */
/* { dg-final { scan-tree-dump-times "replacement for s2 offset: \[0-9\]+, size: 32  to a bitwise type" 4 "esra" } } */
/* { dg-final { scan-tree-dump-times "replacement for s3 offset: \[0-9\]+, size: 32  to a bitwise type" 4 "esra" } } */
/* { dg-final { scan-tree-dump-times "replacement for s4 offset: \[0-9\]+, size: 32  to a bitwise type" 4 "esra" } } */
/* { dg-final { scan-tree-dump-times "replacement for s5 offset: \[0-9\]+, size: 32  to a bitwise type" 4 "esra" } } */
/* { dg-final { scan-tree-dump-times "replacement for s6 offset: \[0-9\]+, size: 32  to a bitwise type" 4 "esra" } } */
/* { dg-final { scan-tree-dump-times "replacement for s7 offset: \[0-9\]+, size: 32  to a bitwise type" 4 "esra" } } */
/* { dg-final { scan-tree-dump-times "replacement for s9 offset: 0, size: 64  to a bitwise type" 1 "esra" } } */
/* { dg-final { scan-tree-dump-times "replacement for s10 offset: \[0-9\]+, size: 32  to a bitwise type" 4 "esra" } } */
/* { dg-final { scan-tree-dump-times "replacement for s11 offset: \[0-9\]+, size: 32  to a bitwise type" 4 "esra" } } */
/* { dg-final { scan-tree-dump "Created a replacement for t11 offset: 0, size: 32" "esra" } } */
/* { dg-final { scan-tree-dump-not "replacement for t11 offset: 0, size: 32  to a bitwise type" "esra" } } */
/* { dg-final { scan-tree-dump-not "Not creating a replacement" "esra" } } */
