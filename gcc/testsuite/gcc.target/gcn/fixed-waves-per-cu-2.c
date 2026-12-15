/* With -mfixed-waves-per-cu, even a kernel that makes no calls and needs few
   registers reserves the whole budget.  */

/* { dg-do compile } */
/* { dg-options "-march=gfx90a -mfixed-waves-per-cu=16 -O2" } */

int
main ()
{
  return 0;
}

/* { dg-final { scan-assembler "\\.amdhsa_kernel\\s+main" } } */
/* { dg-final { scan-assembler "\\.amdhsa_next_free_vgpr\\s+128\\M" } } */
/* { dg-final { scan-assembler "\\.amdhsa_next_free_sgpr\\s+96\\M" } } */
/* { dg-final { scan-assembler "\\.amdhsa_accum_offset\\s+104\\M" } } */
