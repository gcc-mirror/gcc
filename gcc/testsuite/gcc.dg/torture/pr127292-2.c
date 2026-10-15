/* PR tree-optimization/127292 */
/* { dg-do run } */

/* Compare x OUT (T) (x IN C) with a version where C is not known.  */

#define F(T, N, OUT, IN, C)						\
  __attribute__((noipa)) int N (T x) { return x OUT (T) (x IN (T) (C)); } \
  __attribute__((noipa)) int N##_r (T x)				\
  {									\
    volatile T c = (T) (C);						\
    T b = x IN c;							\
    return x OUT b;							\
  }

#define G(T, N, C)							\
  F (T, N##_eq_lt, ==, <, C) F (T, N##_eq_le, ==, <=, C)		\
  F (T, N##_eq_eq, ==, ==, C) F (T, N##_eq_ne, ==, !=, C)		\
  F (T, N##_eq_ge, ==, >=, C) F (T, N##_eq_gt, ==, >, C)		\
  F (T, N##_ne_lt, !=, <, C) F (T, N##_ne_le, !=, <=, C)		\
  F (T, N##_ne_eq, !=, ==, C) F (T, N##_ne_ne, !=, !=, C)		\
  F (T, N##_ne_ge, !=, >=, C) F (T, N##_ne_gt, !=, >, C)

#define CF(N) if (N (x) != N##_r (x)) __builtin_abort ();

#define CG(N)								\
  CF (N##_eq_lt) CF (N##_eq_le) CF (N##_eq_eq) CF (N##_eq_ne)		\
  CF (N##_eq_ge) CF (N##_eq_gt) CF (N##_ne_lt) CF (N##_ne_le)		\
  CF (N##_ne_eq) CF (N##_ne_ne) CF (N##_ne_ge) CF (N##_ne_gt)

#define TYPE(T, N)							\
  G (T, N##_m1, -1) G (T, N##_0, 0) G (T, N##_1, 1) G (T, N##_2, 2)	\
  __attribute__((noipa)) void						\
  check_##N (T x)							\
  {									\
    CG (N##_m1) CG (N##_0) CG (N##_1) CG (N##_2)			\
  }

TYPE (int, i)
TYPE (unsigned, u)
TYPE (signed char, sc)
TYPE (unsigned char, uc)
TYPE (long long, ll)

int
main ()
{
  static const long long vals[]
    = { -__LONG_LONG_MAX__ - 1, -__INT_MAX__ - 1, -3, -2, -1, 0, 1, 2, 3,
	__INT_MAX__, (long long) __INT_MAX__ * 2 + 1, __LONG_LONG_MAX__ };
  for (int i = 0; i < sizeof (vals) / sizeof (vals[0]); i++)
    {
      check_i (vals[i]);
      check_u (vals[i]);
      check_ll (vals[i]);
    }
  for (int i = -128; i < 256; i++)
    {
      check_sc (i);
      check_uc (i);
    }
}
