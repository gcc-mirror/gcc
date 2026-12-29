/* PR target/130021 */
/* { dg-do compile } */
/* { dg-options "-O2 -mavx512f" } */

#define V(T, N) T __attribute__ ((vector_size (N * sizeof (T))))

#define EXTEND_1(NAME, FROM, TO, N)			\
V (TO, N)						\
NAME (void)						\
{							\
  register struct { V (FROM, N) v; } x __asm__ ("ebx");	\
  __asm__ ("" : "=r" (x));				\
  return __builtin_convertvector (x.v, V (TO, N));	\
}

#define EXTEND(NAME, FROM, TO, N)			\
  EXTEND_1 (s##NAME, signed FROM, TO, N)		\
  EXTEND_1 (u##NAME, unsigned FROM, TO, N)

EXTEND (v8qiv8hi, char, short, 8)
EXTEND (v8qiv8si, char, int, 8)
EXTEND (v4qiv4si, char, int, 4)
EXTEND (v4hiv4si, short, int, 4)
EXTEND (v8qiv8di, char, long long, 8)
EXTEND (v4qiv4di, char, long long, 4)
EXTEND (v2qiv2di, char, long long, 2)
EXTEND (v4hiv4di, short, long long, 4)
EXTEND (v2hiv2di, short, long long, 2)
EXTEND (v2siv2di, int, long long, 2)
