/* The wascmp path: a comparison against its inverted comparison.
   Valid only for 1-bit values; in GENERIC (a<b) has type int, where
   ~ and ! differ, so the fold must not use the int formula.  */
/* { dg-do run } */
/* { dg-options "-O2" } */

__attribute__((noipa)) int i_lt(int a, int b) { return (a < b) < (a >= b); }
__attribute__((noipa)) int i_le(int a, int b) { return (a < b) <= (a >= b); }
__attribute__((noipa)) int i_gt(int a, int b) { return (a < b) > (a >= b); }
__attribute__((noipa)) int i_ge(int a, int b) { return (a < b) >= (a >= b); }

__attribute__((noipa)) _Bool b_lt(int a, int b) {
  _Bool x = a < b, y = a >= b;
  return x < y;
}
__attribute__((noipa)) _Bool b_gt(int a, int b) {
  _Bool x = a < b, y = a >= b;
  return x > y;
}
__attribute__((noipa)) _Bool b_not(int a, int b) {
  _Bool x = a < b;
  return x < !x;
}

/* Plain _Bool against its complement-as-not.  */
__attribute__((noipa)) _Bool bb_lt(_Bool x) { return x < !x; }
__attribute__((noipa)) _Bool bb_ge(_Bool x) { return x >= !x; }

int main(void) {
  int v[] = {-2, -1, 0, 1, 2};
  for (int i = 0; i < 5; i++)
    for (int j = 0; j < 5; j++) {
      int a = v[i], b = v[j], lt = a < b;
      /* x < !x  <=>  x == 0;  x > !x  <=>  x == 1.  */
      if (i_lt(a, b) != !lt || i_le(a, b) != !lt)
        __builtin_abort();
      if (i_gt(a, b) != lt || i_ge(a, b) != lt)
        __builtin_abort();
      if (b_lt(a, b) != !lt || b_gt(a, b) != lt)
        __builtin_abort();
      if (b_not(a, b) != !lt)
        __builtin_abort();
    }
  if (bb_lt(0) != 1 || bb_lt(1) != 0)
    __builtin_abort();
  if (bb_ge(0) != 0 || bb_ge(1) != 1)
    __builtin_abort();
  return 0;
}
