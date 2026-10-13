/* Check that SRA keeps floating point replacements of data copied in between
   aggregates when the modes can transfer all bits because SSE math is used,
   and for long double, the padding of which is not part of the value.  */
/* { dg-do compile } */
/* { dg-options "-O2 -msse2 -mfpmath=sse -fdump-tree-esra-details" } */

struct F { float a, b, c, d; };
struct D { double a, b; };
struct L { long double a, b; };

volatile float g;

void
copy_f (struct F *dst, const struct F *src)
{
  struct F sf = *src;
  g = sf.a;
  *dst = sf;
}

void
copy_d (struct D *dst, const struct D *src)
{
  struct D sd = *src;
  *dst = sd;
}

void
copy_l (struct L *dst, const struct L *src)
{
  struct L sl = *src;
  *dst = sl;
}

/* { dg-final { scan-tree-dump "Created a replacement for sf offset: 0, size: 32: sf\\\$a" "esra" } } */
/* { dg-final { scan-tree-dump "Created a replacement for sd offset: 0, size: 64: sd\\\$a" "esra" } } */
/* { dg-final { scan-tree-dump "Created a replacement for sl offset: 0, size: \[0-9\]+: sl\\\$a" "esra" } } */
/* { dg-final { scan-tree-dump-not "to a bitwise type" "esra" } } */
/* { dg-final { scan-tree-dump-not "Not creating a replacement" "esra" } } */
