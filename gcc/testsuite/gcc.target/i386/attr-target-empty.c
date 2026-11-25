/* { dg-do compile } */
/* { dg-options "-O3 -mno-avx" } */

__attribute__((target ("avx2", "")))
void f (int *a, int *b) { for (int i = 0; i < 64; i++) a[i] += b[i]; } /* { dg-warning "empty string in attribute .target." } */

/* { dg-final { scan-assembler-not "%ymm" } } */
