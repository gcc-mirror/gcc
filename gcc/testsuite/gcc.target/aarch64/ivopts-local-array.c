/* { dg-do compile } */
/* { dg-require-effective-target lp64 } */
/* { dg-options "-O2 -fdump-tree-ivopts-details" } */

extern void fill (unsigned *);
extern void use (unsigned);

void
f (unsigned long n)
{
  unsigned buf[64];
  fill (buf);
  for (unsigned long i = 0; i < n; i++)
    use (buf[i]);
}

/* { dg-final { scan-tree-dump {inv_expr [0-9]+:\s+&buf\n} "ivopts" } } */
/* { dg-final { scan-assembler-not {\tldu?r\tw[0-9]+, \[x[0-9]+, -4\]} } } */
