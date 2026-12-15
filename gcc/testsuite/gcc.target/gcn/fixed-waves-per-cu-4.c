/* With -mfixed-waves-per-cu=4 on gfx90a there is one wave per SIMD, so the
   whole combined register file of 512 is available.  At most 256 VGPRs can be
   addressed, so the AVGPRs get the other 256.  */

/* { dg-do compile } */
/* { dg-options "-march=gfx90a -mfixed-waves-per-cu=4 -O2" } */

int
main ()
{
  return 0;
}

/* { dg-final { scan-assembler "\\.amdhsa_kernel\\s+main" } } */
/* { dg-final { scan-assembler "\\.amdhsa_next_free_vgpr\\s+512\\M" } } */
/* { dg-final { scan-assembler "\\.amdhsa_accum_offset\\s+256\\M" } } */
