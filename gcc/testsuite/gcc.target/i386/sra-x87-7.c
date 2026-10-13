/* Check that SRA keeps long double replacements of data copied in between
   aggregates with x87 math because loads and stores in XFmode preserve all
   bits.  */
/* { dg-do compile } */
/* { dg-options "-O2 -mfpmath=387 -mno-sse -fdump-tree-esra-details" } */

struct L { long double a, b; };

volatile long double g;

void
copy_l (struct L *dst, const struct L *src)
{
  struct L sl = *src;
  g = sl.a;
  *dst = sl;
}

/* { dg-final { scan-tree-dump "Created a replacement for sl offset: 0, size: \[0-9\]+: sl\\\$a" "esra" } } */
/* { dg-final { scan-tree-dump-not "to a bitwise type" "esra" } } */
/* { dg-final { scan-tree-dump-not "Not creating a replacement" "esra" } } */
