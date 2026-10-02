/* PR target/88850 */
/* { dg-do compile } */
/* { dg-require-effective-target arm_arch_v7a_neon_ok } */
/* { dg-options "-O2 -fdump-rtl-final" } */
/* { dg-add-options arm_arch_v7a_neon } */

typedef __builtin_neon_qi int8x8_t __attribute__ ((__vector_size__ (8)));
void bar (int8x8_t, int8x8_t);

void
foo (int8x8_t x, int8x8_t y)
{
 bar (y, x);
}

void foo2 (int8x8_t x)
{
  int8x8_t y;
  bar (y, x);
}

/* Check that these 64-bit moves are done in SI.  */
/* { dg-final { scan-rtl-dump "_movsi_vfp" "final" } } */
