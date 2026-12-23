/* { dg-do compile } */
/* { dg-options "-O2 -mavx512fp16 -mavx512vl" } */
/* { dg-final { scan-assembler-times "vcmpph\[ \\t\]+\\\$1,\[^\{\n\r]*%zmm\[0-9\]+\[^\n\r]*%zmm\[0-9\]+\[^\n\r]*%k\[0-9\](?:\{%k\[0-9\]\})?(?:\n|\[ \\t\]+#)" 1 } } */
/* { dg-final { scan-assembler-times "vcmpph\[ \\t\]+\\\$2,\[^\{\n\r]*%zmm\[0-9\]+\[^\n\r]*%zmm\[0-9\]+\[^\n\r]*%k\[0-9\]\{%k\[0-9\]\}(?:\n|\[ \\t\]+#)" 1 } } */
/* { dg-final { scan-assembler-times "vcmpph\[ \\t\]+\\\$3,\[^\n\r]*\{sae\}\[^\n\r]*%zmm\[0-9\]+\[^\n\r]*%zmm\[0-9\]+\[^\n\r]*%k\[0-9\](?:\{%k\[0-9\]\})?(?:\n|\[ \\t\]+#)" 1 } } */
/* { dg-final { scan-assembler-times "vcmpph\[ \\t\]+\\\$4,\[^\n\r]*\{sae\}\[^\n\r]*%zmm\[0-9\]+\[^\n\r]*%zmm\[0-9\]+\[^\n\r]*%k\[0-9\]\{%k\[0-9\]\}(?:\n|\[ \\t\]+#)" 1 } } */
/* { dg-final { scan-assembler-times "vcmpph\[ \\t\]+\\\$5,\[^\n\r]*%ymm\[0-9\]+\[^\n\r]*%ymm\[0-9\]+\[^\n\r]*%k\[0-9\](?:\{%k\[0-9\]\})?(?:\n|\[ \\t\]+#)" 1 } } */
/* { dg-final { scan-assembler-times "vcmpph\[ \\t\]+\\\$6,\[^\n\r]*%ymm\[0-9\]+\[^\n\r]*%ymm\[0-9\]+\[^\n\r]*%k\[0-9\]\{%k\[0-9\]\}(?:\n|\[ \\t\]+#)" 1 } } */
/* { dg-final { scan-assembler-times "vcmpph\[ \\t\]+\\\$7,\[^\n\r]*%xmm\[0-9\]+\[^\n\r]*%xmm\[0-9\]+\[^\n\r]*%k\[0-9\](?:\{%k\[0-9\]\})?(?:\n|\[ \\t\]+#)" 1 } } */
/* { dg-final { scan-assembler-times "vcmpph\[ \\t\]+\\\$8,\[^\n\r]*%xmm\[0-9\]+\[^\n\r]*%xmm\[0-9\]+\[^\n\r]*%k\[0-9\]\{%k\[0-9\]\}(?:\n|\[ \\t\]+#)" 1 } } */
/* { dg-final { scan-assembler-times "vcmpph\[^\n\r\]*%k\[0-9\]\{%k\[0-9\]\}" 4 { target __OPTIMIZE__ } } } */

#include <immintrin.h>

volatile __m512h x1, x2;
volatile __m256h x3, x4;
volatile __m128h x5, x6;
volatile __mmask32 res, m32;
volatile __mmask16 res1, m16;
volatile __mmask8 res2, m8;

/* The parentheses keep a function-like macro from being expanded.
   Without optimization there are only macros.  */
#ifdef __OPTIMIZE__
#define CALL(NAME) (NAME)
#else
#define CALL(NAME) NAME
#endif

void extern
avx512f_test (void)
{
  res = CALL (_mm512_cmp_ph_mask) (x1, x2, 1);
  res = CALL (_mm512_mask_cmp_ph_mask) (m32, x1, x2, 2);
  res = CALL (_mm512_cmp_round_ph_mask) (x1, x2, 3, 8);
  res = CALL (_mm512_mask_cmp_round_ph_mask) (m32, x1, x2, 4, 8);
  res1 = CALL (_mm256_cmp_ph_mask) (x3, x4, 5);
  res1 = CALL (_mm256_mask_cmp_ph_mask) (m16, x3, x4, 6);
  res2 = CALL (_mm_cmp_ph_mask) (x5, x6, 7);
  res2 = CALL (_mm_mask_cmp_ph_mask) (m8, x5, x6, 8);
}
