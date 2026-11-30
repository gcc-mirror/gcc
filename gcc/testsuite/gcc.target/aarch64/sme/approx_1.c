/* { dg-options "-Ofast -mlow-precision-sqrt -mlow-precision-div" } */

float fsqrt (float x) __arm_streaming { return __builtin_sqrtf (x); }
double dsqrt (double x) __arm_streaming { return __builtin_sqrt (x); }
float fdiv (float x, float y) __arm_streaming { return x / y; }
double ddiv (double x, double y) __arm_streaming { return x / y; }

void
vsqrt (float *restrict a, float *restrict b, int n) __arm_streaming
{
  for (int i = 0; i < n; i++)
    a[i] = __builtin_sqrtf (b[i]);
}

void
vdiv (float *restrict a, float *restrict b, float *restrict c, int n)
  __arm_streaming
{
  for (int i = 0; i < n; i++)
    a[i] = b[i] / c[i];
}

/* { dg-final { scan-assembler-times {\tfsqrt\t[sd][0-9]+} 2 } } */
/* { dg-final { scan-assembler-times {\tfdiv\t[sd][0-9]+} 2 } } */
/* { dg-final { scan-assembler-not {\tfrsqrte\t[sd][0-9]+} } } */
/* { dg-final { scan-assembler-not {\tfrecpe\t[sd][0-9]+} } } */
/* { dg-final { scan-assembler {\tfrsqrte\tz[0-9]+\.s} } } */
/* { dg-final { scan-assembler {\tfrecpe\tz[0-9]+\.s} } } */
