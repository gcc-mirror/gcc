/* PR tree-optimization/127292 */
/* { dg-do run } */

/* Compare x OUT (T) (x IN C) for a signed one-bit bitfield x with a
   version where C is not known.  The extra variables keep the front end
   from folding to BIT_FIELD_REFs.  */

struct s1
{
  int s : 1;
};

#define F(N, OUT, IN, C)						\
  __attribute__((noipa)) int N (struct s1 a)				\
  {									\
    struct s1 b;							\
    struct s1 c = a;							\
    int t = a.s;							\
    b.s = (t IN (C));							\
    int t1 = b.s;							\
    int t2 = c.s;							\
    return t2 OUT t1;							\
  }									\
  __attribute__((noipa)) int N##_r (struct s1 a)			\
  {									\
    volatile int vc = (C);						\
    struct s1 b;							\
    b.s = (a.s IN vc);							\
    int t1 = b.s;							\
    int t2 = a.s;							\
    return t2 OUT t1;							\
  }

#define G(N, C)								\
  F (N##_eq_lt, ==, <, C) F (N##_eq_le, ==, <=, C)			\
  F (N##_eq_eq, ==, ==, C) F (N##_eq_ne, ==, !=, C)			\
  F (N##_eq_ge, ==, >=, C) F (N##_eq_gt, ==, >, C)			\
  F (N##_ne_lt, !=, <, C) F (N##_ne_le, !=, <=, C)			\
  F (N##_ne_eq, !=, ==, C) F (N##_ne_ne, !=, !=, C)			\
  F (N##_ne_ge, !=, >=, C) F (N##_ne_gt, !=, >, C)

#define CF(N) if (N (x) != N##_r (x)) __builtin_abort ();

#define CG(N)								\
  CF (N##_eq_lt) CF (N##_eq_le) CF (N##_eq_eq) CF (N##_eq_ne)		\
  CF (N##_eq_ge) CF (N##_eq_gt) CF (N##_ne_lt) CF (N##_ne_le)		\
  CF (N##_ne_eq) CF (N##_ne_ne) CF (N##_ne_ge) CF (N##_ne_gt)

G (m1, -1)
G (z, 0)

int
main ()
{
  struct s1 x;
  x.s = -1;
  CG (m1) CG (z)
  x.s = 0;
  CG (m1) CG (z)
}
