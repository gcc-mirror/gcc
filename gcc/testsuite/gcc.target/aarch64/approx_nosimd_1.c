/* { dg-do assemble } */
/* { dg-options "-Ofast -march=armv8-a+nosimd -mlow-precision-sqrt -mlow-precision-div -save-temps" } */

float fsqrt (float x) { return __builtin_sqrtf (x); }
double dsqrt (double x) { return __builtin_sqrt (x); }
float fdiv (float x, float y) { return x / y; }
double ddiv (double x, double y) { return x / y; }

/* { dg-final { scan-assembler-times {\tfsqrt\t} 2 } } */
/* { dg-final { scan-assembler-times {\tfdiv\t} 2 } } */
