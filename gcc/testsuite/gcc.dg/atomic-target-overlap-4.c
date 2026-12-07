/* The boolean result of an atomic operation is assigned to the offset of
   the location it operates on in a loop.  The call's result is anonymous
   after inlining, so where bool is as wide as a pointer, expansion gets
   the offset register as the target.  */
/* { dg-do run } */
/* { dg-require-effective-target sync_char_short } */
/* { dg-options "-O2" } */

union u { char c[2 * sizeof (_Bool)]; _Bool b[2]; } a;

/* &a.b[1] for X == 1.  */
#define P(X) ((_Bool *) (a.c + sizeof (_Bool) - 1 + (X)))

static inline _Bool
test_and_set_1 (_Bool *p)
{
  return __atomic_test_and_set (p, __ATOMIC_SEQ_CST);
}

static inline _Bool
compare_exchange_1 (_Bool *p, _Bool *e)
{
  return __atomic_compare_exchange_n (p, e, 1, 0, __ATOMIC_SEQ_CST,
				      __ATOMIC_SEQ_CST);
}

static inline _Bool
bool_compare_and_swap_1 (_Bool *p)
{
  return __sync_bool_compare_and_swap (p, 0, 1);
}

#define A(NAME, ...) \
__attribute__((noipa)) _Bool					\
NAME (_Bool x, int n)						\
{								\
  _Bool e = 0;							\
  for (int i = 0; i < n; i++)					\
    x = NAME##_1 (__VA_ARGS__);					\
  return x;							\
}

A (test_and_set, P (x))
A (compare_exchange, P (x), &e)
A (bool_compare_and_swap, P (x))

/* The value test_and_set stores is target-specific.  */
static int
set_p (int i)
{
  for (unsigned j = 0; j < sizeof (_Bool); j++)
    if (a.c[i * sizeof (_Bool) + j])
      return 1;
  return 0;
}

#define C(FN, RET) \
  a.b[0] = 0;							\
  a.b[1] = 0;							\
  if (FN (1, 1) != (RET) || set_p (0) || !set_p (1))		\
    __builtin_abort ();

int
main (void)
{
  C (test_and_set, 0)
  C (compare_exchange, 1)
  C (bool_compare_and_swap, 1)
  return 0;
}
