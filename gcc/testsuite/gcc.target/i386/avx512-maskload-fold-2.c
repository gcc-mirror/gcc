/* PR target/123997 */
/* { dg-do compile } */
/* { dg-options "-O3 -march=x86-64-v4 --param vect-partial-vector-usage=1" } */

/* { dg-final { scan-assembler-not "vsubps\[ \\t\]+\[^\n\]*\\(\[^\n\]*%zmm\[0-9\]+\{%k\[1-7\]\}\{z\}" } } */

void vector_sub_no_fold (float *__restrict dst, const float *__restrict a,
                         float b, int n)
{ for (int i = 0; i < n; i++) dst[i] = a[i] - b; }
