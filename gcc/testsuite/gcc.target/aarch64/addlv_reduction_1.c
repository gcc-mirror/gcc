/* { dg-do compile } */
/* { dg-options "-O3" } */

#define DEF(NAME, TYPE, EXPR)					\
  __attribute__ ((noipa)) unsigned long long			\
  NAME (const TYPE *a, const TYPE *b, int n)			\
  {								\
    long long acc = 3;						\
    for (int i = 0; i < n; i++)					\
      acc = (unsigned long long) acc				\
	    + (unsigned long long) (EXPR);			\
    return acc;							\
  }

DEF (sum_s8, signed char, a[i])
DEF (sum_u8, unsigned char, a[i])
DEF (dot_s8, signed char, (long long) a[i] * b[i])
DEF (dot_u8, unsigned char, (long long) a[i] * b[i])
