/* { dg-do run { target aarch64_sve256_hw } } */
/* { dg-options "-O3 -msve-vector-bits=256" } */

#define N 8

#define TEST(MASK)						\
  __attribute__((noipa)) void					\
  f_##MASK (int *restrict dst, int *restrict src)		\
  {								\
    for (int i = 0; i < N; i++)					\
      if ((MASK >> i) & 1)					\
	dst[i] = src[i];					\
  }								\
  static void							\
  check_##MASK (void)						\
  {								\
    int src[N], dst[N];						\
    for (int i = 0; i < N; i++)					\
      {								\
	src[i] = i + 1;						\
	dst[i] = -1;						\
      }								\
    f_##MASK (dst, src);					\
    for (int i = 0; i < N; i++)					\
      if (dst[i] != (((MASK >> i) & 1) ? src[i] : -1))		\
	__builtin_abort ();					\
  }

TEST (2)
TEST (253)

int
main (void)
{
  check_2 ();
  check_253 ();
  return 0;
}
