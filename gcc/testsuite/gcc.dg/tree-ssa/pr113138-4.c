/* Vector operands must not ICE (TYPE_PRECISION/wide_int_to_tree on a
   VECTOR_TYPE) and, if folded, must stay correct.  */
/* { dg-do run } */
/* { dg-options "-O2 -Wno-psabi" } */

typedef int v4si __attribute__((vector_size(16)));
typedef unsigned v4ui __attribute__((vector_size(16)));

__attribute__((noipa)) v4si lt_s(v4si x) { return x < ~x; }
__attribute__((noipa)) v4si ge_s(v4si x) { return x >= ~x; }
__attribute__((noipa)) v4si lt_u(v4ui x) { return x < ~x; }
__attribute__((noipa)) v4si ge_u(v4ui x) { return x >= ~x; }

int main(void) {
  v4si s = {0, -1, __INT_MAX__, -__INT_MAX__ - 1};
  v4ui u = {0, 0x7fffffffu, 0x80000000u, 0xffffffffu};
  v4si a = lt_s(s), b = ge_s(s), c = lt_u(u), d = ge_u(u);
  for (int i = 0; i < 4; i++) {
    if (a[i] != (s[i] < 0 ? -1 : 0))
      __builtin_abort();
    if (b[i] != (s[i] >= 0 ? -1 : 0))
      __builtin_abort();
    if (c[i] != (u[i] < 0x80000000u ? -1 : 0))
      __builtin_abort();
    if (d[i] != (u[i] >= 0x80000000u ? -1 : 0))
      __builtin_abort();
  }
  return 0;
}
