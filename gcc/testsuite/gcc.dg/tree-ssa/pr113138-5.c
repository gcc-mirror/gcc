/* Exhaustive check at odd precisions: _BitInt is not promoted, so the
   comparison really happens in a prec-N type.  */
/* { dg-do run { target bitint } } */
/* { dg-options "-O2 -std=c23" } */

#define FN(N, BITS)                                                            \
  typedef signed _BitInt(BITS) s##N;                                           \
  typedef unsigned _BitInt(BITS) u##N;                                         \
  __attribute__((noipa)) _Bool slt##N(s##N x) { return x < ~x; }               \
  __attribute__((noipa)) _Bool sge##N(s##N x) { return x >= ~x; }              \
  __attribute__((noipa)) _Bool ult##N(u##N x) { return x < ~x; }               \
  __attribute__((noipa)) _Bool uge##N(u##N x) { return x >= ~x; }              \
  static void check##N(void) {                                                 \
    for (long i = -(1L << (BITS - 1)); i < (1L << (BITS - 1)); i++) {          \
      s##N x = (s##N)i;                                                        \
      if (slt##N(x) != (x < 0) || sge##N(x) != (x >= 0))                       \
        __builtin_abort();                                                     \
    }                                                                          \
    for (long i = 0; i < (1L << BITS); i++) {                                  \
      u##N x = (u##N)i;                                                        \
      _Bool hi = x >> (BITS - 1);                                              \
      if (ult##N(x) != !hi || uge##N(x) != hi)                                 \
        __builtin_abort();                                                     \
    }                                                                          \
  }

FN(2, 2)
FN(3, 3)
FN(7, 7)
FN(9, 9)
FN(13, 13)

int main(void) {
  check2();
  check3();
  check7();
  check9();
  check13();
  return 0;
}
