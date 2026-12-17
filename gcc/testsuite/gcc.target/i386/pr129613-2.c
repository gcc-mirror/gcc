/* PR target/129613 */
/* { dg-do compile } */
/* { dg-options "-O2 -mavx -mfpmath=sse -ffast-math -mno-recip -masm=att" } */

typedef float v4sf __attribute__ ((vector_size (16)));
typedef float v8sf __attribute__ ((vector_size (32)));

v4sf
foo (v4sf x)
{
  return (v4sf) { 1, 1, 1, 1 } / __builtin_ia32_sqrtps_nr (x);
}

v8sf
bar (v8sf x)
{
  return (v8sf) { 1, 1, 1, 1, 1, 1, 1, 1 } / __builtin_ia32_sqrtps_nr256 (x);
}

/* { dg-final { scan-assembler-times "vrsqrtps\[ \\t\]+\[^\n\]*%xmm" 1 } } */
/* { dg-final { scan-assembler-times "vrsqrtps\[ \\t\]+\[^\n\]*%ymm" 1 } } */
/* { dg-final { scan-assembler-not "vsqrtps" } } */
/* { dg-final { scan-assembler-not "vdivps" } } */
