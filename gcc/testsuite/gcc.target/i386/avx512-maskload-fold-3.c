/* PR target/123997 */
/* { dg-do compile } */
/* { dg-options "-O3 -march=x86-64-v4 --param vect-partial-vector-usage=1" } */

/* There is no masked byte/word logic insn; check the fold patterns
   reject these instead of ICEing in split1.  */

#include <immintrin.h>

typedef unsigned char u8;
typedef unsigned short u16;
typedef char v64qi __attribute__ ((vector_size (64)));

/* Unmasked and: zero_absorbing_operator.  */
void and_u8 (u8 *__restrict dst, const u8 *__restrict a,
             const u8 *__restrict b, int n)
{ for (int i = 0; i < n; ++i) dst[i] = a[i] & b[i]; }

void and_u16 (u16 *__restrict dst, const u16 *__restrict a,
              const u16 *__restrict b, int n)
{ for (int i = 0; i < n; ++i) dst[i] = a[i] & b[i]; }

/* Outer-masked xor: maskload_fold_comm_operator.  */
__m512i
xor_v64qi (const void *p, __mmask64 k, v64qi x)
{
  return _mm512_maskz_mov_epi8 (k, (__m512i)
	   ((v64qi) _mm512_maskz_loadu_epi8 (k, p) ^ x));
}
