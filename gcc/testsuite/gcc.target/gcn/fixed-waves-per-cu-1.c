/* With -mfixed-waves-per-cu, non-kernel functions get the same register
   budget as kernels, and kernels reserve the whole budget.  On gfx90a, 16
   waves per CU is 4 per SIMD, i.e. 128 of the 512 combined VGPRs and AVGPRs;
   the AVGPRs keep the 24 that normal functions get by default.  */

/* { dg-do compile } */
/* { dg-options "-march=gfx90a -mfixed-waves-per-cu=16 -O2 -fdump-tree-ivopts-details" } */

/* A normal function.  */

__attribute__((noinline)) void
f (double *a, double *b, int n)
{
  for (int i = 0; i < n; i++)
    a[i] = b[i] * 2.0;
}

double *x, *y;
int n;

/* main is compiled as a kernel.  */

int
main ()
{
  f (x, y, n);
  for (int i = 0; i < n; i++)
    x[i] += y[i];
  return 0;
}

/* { dg-final { scan-assembler "\\.amdhsa_kernel\\s+main" } } */
/* { dg-final { scan-assembler "\\.amdhsa_next_free_vgpr\\s+128\\M" } } */
/* { dg-final { scan-assembler "\\.amdhsa_next_free_sgpr\\s+96\\M" } } */
/* { dg-final { scan-assembler "\\.amdhsa_accum_offset\\s+104\\M" } } */
/* { dg-final { scan-tree-dump-times "target_avail_regs 78" 2 "ivopts" } } */
