/* PR target/130021 */
/* { dg-do compile } */
/* { dg-options "-O2 -msse2 -mno-sse4.1" } */

#define V(T, N) T __attribute__ ((vector_size (N * sizeof (T))))

#define FROM_GPR(NAME, FROM, TO, N)			\
V (TO, N)						\
from_##NAME (void)					\
{							\
  register struct { V (FROM, N) v; } x __asm__ ("ebx");	\
  __asm__ ("" : "=r" (x));				\
  return __builtin_convertvector (x.v, V (TO, N));	\
}

#define TO_GPR(NAME, FROM, TO, N)			\
void							\
to_##NAME (V (FROM, N) x)				\
{							\
  register V (TO, N) y __asm__ ("ebx");			\
  y = __builtin_convertvector (x, V (TO, N));		\
  __asm__ ("" : : "r" (y));				\
}

FROM_GPR (sv8qiv8hi, signed char, short, 8)
FROM_GPR (sv4hiv4si, signed short, int, 4)
FROM_GPR (sv2siv2di, signed int, long long, 2)
FROM_GPR (sv4qiv4hi, signed char, short, 4)
FROM_GPR (sv2hiv2si, signed short, int, 2)
FROM_GPR (sv2qiv2hi, signed char, short, 2)
FROM_GPR (uv8qiv8hi, unsigned char, short, 8)
FROM_GPR (uv4hiv4si, unsigned short, int, 4)
FROM_GPR (uv2siv2di, unsigned int, long long, 2)
FROM_GPR (uv4qiv4hi, unsigned char, short, 4)
FROM_GPR (uv2hiv2si, unsigned short, int, 2)
FROM_GPR (uv2qiv2hi, unsigned char, short, 2)

TO_GPR (sv4qiv4hi, signed char, short, 4)
TO_GPR (sv2hiv2si, signed short, int, 2)
TO_GPR (sv2qiv2hi, signed char, short, 2)
TO_GPR (uv4qiv4hi, unsigned char, short, 4)
TO_GPR (uv2hiv2si, unsigned short, int, 2)
TO_GPR (uv2qiv2hi, unsigned char, short, 2)
