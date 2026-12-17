/* PR target/123997 */
/* { dg-do compile } */
/* { dg-options "-O3 -march=x86-64-v4 --param vect-partial-vector-usage=1" } */

/* { dg-final { scan-assembler-times "vaddpd\[ \\t\]+\[^\n\]*\\(\[^\n\]*%zmm\[0-9\]+\{%k\[1-7\]\}\{z\}" 1 } } */
/* { dg-final { scan-assembler-times "vmulpd\[ \\t\]+\[^\n\]*\\(\[^\n\]*%zmm\[0-9\]+\{%k\[1-7\]\}\{z\}" 1 } } */
/* { dg-final { scan-assembler-times "vpmulld\[ \\t\]+\[^\n\]*\\(\[^\n\]*%zmm\[0-9\]+\{%k\[1-7\]\}\{z\}" 1 } } */
/* { dg-final { scan-assembler-times "vsubps\[ \\t\]+\[^\n\]*\\(\[^\n\]*%zmm\[0-9\]+\{%k\[1-7\]\}\{z\}" 1 } } */

void vector_add_fp (double *__restrict dst, const double *__restrict a,
                    const double *__restrict b, int n)
{ for (int i = 0; i < n; ++i) dst[i] = a[i] + b[i]; }

void vector_mul_fp (double *__restrict dst, const double *__restrict a,
                    const double *__restrict b, int n)
{ for (int i = 0; i < n; ++i) dst[i] = a[i] * b[i]; }

void vector_mul_int (int *__restrict dst, const int *__restrict a,
                     const int *__restrict b, int n)
{ for (int i = 0; i < n; ++i) dst[i] = a[i] * b[i]; }

void vector_sub_fp (float *__restrict dst, const float *__restrict a,
                    const float *__restrict b, int n)
{ for (int i = 0; i < n; ++i) dst[i] = a[i] - b[i]; }
