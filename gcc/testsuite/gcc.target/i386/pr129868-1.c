/* PR target/129868 */
/* { dg-do run { target { ! ia32 } } } */
/* { dg-options "-O2 -save-temps -masm=att" } */

#include <immintrin.h>

typedef unsigned long long u64;
typedef unsigned int u32;

/* Subtrahends around the signed 32-bit boundary.  The sbb immediate is
   sign-extended, so 2147483647 and -2147483648 fit and 2147483648 does not.  */
#define F64(N, C) \
__attribute__((noipa)) u64 \
f64_##N (u64 x, u64 y) \
{ \
  u64 d, r; \
  unsigned char cf = _subborrow_u64 (0, x, y, &d); \
  _subborrow_u64 (cf, d, C, &r); \
  return r; \
}

#define F32(N, C) \
__attribute__((noipa)) u32 \
f32_##N (u32 x, u32 y) \
{ \
  u32 d, r; \
  unsigned char cf = _subborrow_u32 (0, x, y, &d); \
  _subborrow_u32 (cf, d, C, &r); \
  return r; \
}

F64 (0, 0x7fffffffULL)
F64 (1, 0x80000000ULL)
F64 (2, 0x80000001ULL)
F64 (3, 0xffffffff80000000ULL)
F64 (4, 0xffffffff7fffffffULL)
F64 (5, 0xffffffff80000001ULL)
F32 (0, 0x7fffffffU)
F32 (1, 0x80000000U)
F32 (2, 0x80000001U)

/* The expression from the PR.  */
__attribute__((noipa)) u64
pr (u64 a, u64 b)
{
  u64 d = b - a;
  return d - 2147483648ULL - (d > b);
}

static const u64 v[] = {
  0, 1, 3, 5, 0x7fffffffULL, 0x80000000ULL, 0x80000001ULL, 0xffffffffULL,
  0x100000000ULL, 0x7fffffffffffffffULL, 0x8000000000000000ULL,
  0xffffffff7fffffffULL, 0xffffffff80000000ULL, 0xffffffff80000001ULL,
  ~0ULL
};

int
main (void)
{
  if (pr (5, 3) != 18446744071562067965ULL)
    __builtin_abort ();

  for (unsigned i = 0; i < sizeof v / sizeof v[0]; i++)
    for (unsigned j = 0; j < sizeof v / sizeof v[0]; j++)
      {
	u64 x = v[i], y = v[j];
	u64 b = x < y;
	u32 x32 = x, y32 = y;
	u32 b32 = x32 < y32;
	if (f64_0 (x, y) != x - y - 0x7fffffffULL - b
	    || f64_1 (x, y) != x - y - 0x80000000ULL - b
	    || f64_2 (x, y) != x - y - 0x80000001ULL - b
	    || f64_3 (x, y) != x - y - 0xffffffff80000000ULL - b
	    || f64_4 (x, y) != x - y - 0xffffffff7fffffffULL - b
	    || f64_5 (x, y) != x - y - 0xffffffff80000001ULL - b
	    || f32_0 (x32, y32) != x32 - y32 - 0x7fffffffU - b32
	    || f32_1 (x32, y32) != x32 - y32 - 0x80000000U - b32
	    || f32_2 (x32, y32) != x32 - y32 - 0x80000001U - b32)
	  __builtin_abort ();
      }
  return 0;
}

/* { dg-final { scan-assembler "sbbq\[ \\t\]+\\\$2147483647," } } */
/* { dg-final { scan-assembler "sbbq\[ \\t\]+\\\$-2147483648," } } */
/* { dg-final { scan-assembler "sbbq\[ \\t\]+\\\$-2147483647," } } */
/* { dg-final { scan-assembler-not "sbbq\[ \\t\]+\\\$2147483648," } } */
