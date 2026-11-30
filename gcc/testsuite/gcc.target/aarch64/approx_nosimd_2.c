/* { dg-do assemble } */
/* { dg-options "-Ofast -mcpu=exynos-m1+nosimd -save-temps" } */

float fsqrt (float x) { return __builtin_sqrtf (x); }
double dsqrt (double x) { return __builtin_sqrt (x); }

/* { dg-final { scan-assembler-times {\tfsqrt\t} 2 } } */
