/* { dg-do run } */
/* { dg-options "-O2 -fno-signed-zeros" } */
/* { dg-require-effective-target c99_runtime } */
/* { dg-add-options ieee } */

#define TEST(TYPE, FLOOR, CEIL, EPS)					\
__attribute__((noipa)) TYPE						\
round_##TYPE (TYPE x)							\
{									\
  return x - FLOOR (x) < CEIL (x) - x ? FLOOR (x) : CEIL (x);		\
}									\
									\
static void								\
test_##TYPE (void)							\
{									\
  volatile TYPE below_half = (TYPE) 0.5 - EPS / 4;			\
  volatile TYPE odd = 1 / EPS + 1;					\
  if (round_##TYPE (below_half) != 0)					\
    __builtin_abort ();							\
  if (round_##TYPE (odd) != odd)					\
    __builtin_abort ();							\
}

TEST (float, __builtin_floorf, __builtin_ceilf, __FLT_EPSILON__)
TEST (double, __builtin_floor, __builtin_ceil, __DBL_EPSILON__)

int
main (void)
{
  test_float ();
  test_double ();
  return 0;
}
