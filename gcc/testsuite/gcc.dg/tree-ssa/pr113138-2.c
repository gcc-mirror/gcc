/* Runtime check of the x CMP ~x fold at type boundaries.  */
/* { dg-do run } */
/* { dg-options "-O2" } */

#include <limits.h>

/* Opaque reference: the compiler cannot see that y == ~x.  */
#define REF(N, TYPE, OP)                                                       \
  __attribute__((noipa)) _Bool ref_##N(TYPE x, TYPE y) { return x OP y; }

#define FN(N, TYPE, OP)                                                        \
  REF(N, TYPE, OP)                                                             \
  __attribute__((noipa)) _Bool N(TYPE x) { return x OP ~x; }                   \
  __attribute__((noipa)) _Bool N##_swap(TYPE x) { return ~x OP x; }            \
  __attribute__((noipa)) _Bool N##_sep(TYPE x) {                               \
    TYPE y = ~x;                                                               \
    return x OP y;                                                             \
  }

#define ALL(S, TYPE)                                                           \
  FN(lt_##S, TYPE, <)                                                          \
  FN(le_##S, TYPE, <=) FN(gt_##S, TYPE, >) FN(ge_##S, TYPE, >=)

ALL(si, int)
ALL(ui, unsigned)
ALL(sl, long long)
ALL(ul, unsigned long long)

#define CHECK1(N, TYPE, X)                                                     \
  do {                                                                         \
    TYPE x_ = (X);                                                             \
    if (N(x_) != ref_##N(x_, ~x_))                                             \
      __builtin_abort();                                                       \
    if (N##_swap(x_) != ref_##N(~x_, x_))                                      \
      __builtin_abort();                                                       \
    if (N##_sep(x_) != ref_##N(x_, ~x_))                                       \
      __builtin_abort();                                                       \
  } while (0)

#define CHECK(S, TYPE, X)                                                      \
  do {                                                                         \
    CHECK1(lt_##S, TYPE, X);                                                   \
    CHECK1(le_##S, TYPE, X);                                                   \
    CHECK1(gt_##S, TYPE, X);                                                   \
    CHECK1(ge_##S, TYPE, X);                                                   \
  } while (0)

int main(void) {
  int si[] = {0, 1, -1, 2, -2, INT_MAX, INT_MIN, INT_MAX - 1, INT_MIN + 1};
  unsigned ui[] = {
      0,           1,           2,           UINT_MAX,   UINT_MAX - 1,
      0x7fffffffu, 0x80000000u, 0x7ffffffeu, 0x80000001u};
  long long sl[] = {
      0, 1, -1, LLONG_MAX, LLONG_MIN, LLONG_MAX - 1, LLONG_MIN + 1};
  unsigned long long ul[] = {0,
                             1,
                             ULLONG_MAX,
                             ULLONG_MAX - 1,
                             0x7fffffffffffffffull,
                             0x8000000000000000ull,
                             0x8000000000000001ull};

  for (unsigned i = 0; i < sizeof si / sizeof si[0]; i++)
    CHECK(si, int, si[i]);
  for (unsigned i = 0; i < sizeof ui / sizeof ui[0]; i++)
    CHECK(ui, unsigned, ui[i]);
  for (unsigned i = 0; i < sizeof sl / sizeof sl[0]; i++)
    CHECK(sl, long long, sl[i]);
  for (unsigned i = 0; i < sizeof ul / sizeof ul[0]; i++)
    CHECK(ul, unsigned long long, ul[i]);

  /* Spot-check the closed form so the reference itself is trusted.  */
  if (!lt_si(-1) || lt_si(0) || !ge_si(0) || ge_si(-1))
    __builtin_abort();
  if (!lt_ui(0x7fffffffu) || lt_ui(0x80000000u))
    __builtin_abort();
  if (!ge_ui(0x80000000u) || ge_ui(0x7fffffffu))
    __builtin_abort();
  return 0;
}
