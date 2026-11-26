/* PR target/129020 */
/* { dg-do assemble { target { apxf && { ! ia32 } } } } */
/* { dg-options "-O2 -mavx512f -mno-avx512vl -mapxf -ffixed-rax -ffixed-rbx -ffixed-rcx -ffixed-rdx -ffixed-rsi -ffixed-rbp -ffixed-r8 -ffixed-r9 -ffixed-r10 -ffixed-r11 -ffixed-r12 -ffixed-r13 -ffixed-r14 -ffixed-r15" } */

#include <immintrin.h>

typedef char v32qi __attribute__((vector_size (32)));

__m256i
ani (__m256i a, const __m256i **pp)
{
  return _mm256_add_epi64 (_mm256_andnot_si256 (a, *pp[0]),
			   _mm256_andnot_si256 (a, *pp[1]));
}

__m128i
ani2 (__m128i a, const __m128i **pp)
{
  return _mm_add_epi64 (_mm_andnot_si128 (a, *pp[0]),
			_mm_andnot_si128 (a, *pp[1]));
}

v32qi
anq (v32qi a, const v32qi **pp)
{
  return (~a & *pp[0]) + (~a & *pp[1]);
}
