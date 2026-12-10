/* { dg-do run } */
/* { dg-additional-options "-ftrapping-math" } */
/* { dg-add-options ieee } */
/* { dg-add-options float16 } */

/* A select whose condition is a comparison forwarded into it, tested on
   every ordered, unordered and quiet NaN-aware comparison.  NANRES is the
   result when either operand is a NaN.  */

#define SEL(NAME, TYPE, EXPR)					\
  TYPE __attribute__((noipa))					\
  NAME (TYPE a, TYPE b, TYPE x, TYPE y)				\
  {								\
    return (EXPR) ? x : y;					\
  }

#define TESTS(SUF, TYPE)					\
SEL (lt##SUF, TYPE, a < b)					\
SEL (le##SUF, TYPE, a <= b)					\
SEL (gt##SUF, TYPE, a > b)					\
SEL (ge##SUF, TYPE, a >= b)					\
SEL (eq##SUF, TYPE, a == b)					\
SEL (ne##SUF, TYPE, a != b)					\
SEL (unord##SUF, TYPE, __builtin_isunordered (a, b))		\
SEL (lg##SUF, TYPE, __builtin_islessgreater (a, b))		\
SEL (ult##SUF, TYPE, !(a >= b))					\
SEL (ule##SUF, TYPE, !(a > b))					\
SEL (ugt##SUF, TYPE, !(a <= b))					\
SEL (uge##SUF, TYPE, !(a < b))					\
SEL (ord##SUF, TYPE, !__builtin_isunordered (a, b))		\
								\
static void							\
check##SUF (void)						\
{								\
  TYPE v[3] = { 1, 2, (TYPE) __builtin_nan ("") };		\
  for (int i = 0; i < 3; i++)					\
    for (int j = 0; j < 3; j++)					\
      {								\
	TYPE a = v[i], b = v[j];				\
	int nan = (i == 2 || j == 2);				\
	if (lt##SUF (a, b, 10, 20) != (nan ? 20 : (a < b ? 10 : 20)))	\
	  __builtin_abort ();					\
	if (le##SUF (a, b, 10, 20) != (nan ? 20 : (a <= b ? 10 : 20)))	\
	  __builtin_abort ();					\
	if (gt##SUF (a, b, 10, 20) != (nan ? 20 : (a > b ? 10 : 20)))	\
	  __builtin_abort ();					\
	if (ge##SUF (a, b, 10, 20) != (nan ? 20 : (a >= b ? 10 : 20)))	\
	  __builtin_abort ();					\
	if (eq##SUF (a, b, 10, 20) != (nan ? 20 : (a == b ? 10 : 20)))	\
	  __builtin_abort ();					\
	if (ne##SUF (a, b, 10, 20) != (nan ? 10 : (a != b ? 10 : 20)))	\
	  __builtin_abort ();					\
	if (unord##SUF (a, b, 10, 20) != (nan ? 10 : 20))	\
	  __builtin_abort ();					\
	if (lg##SUF (a, b, 10, 20) != (nan ? 20 : (a != b ? 10 : 20)))	\
	  __builtin_abort ();					\
	if (ult##SUF (a, b, 10, 20) != (nan ? 10 : (a < b ? 10 : 20)))	\
	  __builtin_abort ();					\
	if (ule##SUF (a, b, 10, 20) != (nan ? 10 : (a <= b ? 10 : 20)))	\
	  __builtin_abort ();					\
	if (ugt##SUF (a, b, 10, 20) != (nan ? 10 : (a > b ? 10 : 20)))	\
	  __builtin_abort ();					\
	if (uge##SUF (a, b, 10, 20) != (nan ? 10 : (a >= b ? 10 : 20)))	\
	  __builtin_abort ();					\
	if (ord##SUF (a, b, 10, 20) != (nan ? 20 : 10))		\
	  __builtin_abort ();					\
      }								\
}

TESTS (f, float)
TESTS (d, double)
#ifdef __FLT16_MAX__
TESTS (h, _Float16)
#endif

int
main (void)
{
  checkf ();
  checkd ();
#ifdef __FLT16_MAX__
  checkh ();
#endif
  return 0;
}
