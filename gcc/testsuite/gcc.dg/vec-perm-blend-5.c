/* { dg-do run } */
/* { dg-options "-O2 -fgimple -Wno-psabi" } */

typedef int v2si __attribute__((vector_size (8)));
typedef int v4si __attribute__((vector_size (16)));

void __GIMPLE (ssa, startwith ("forwprop")) __attribute__((noipa))
f (v4si *p, v2si a, v2si b)
{
  v2si _1;
  v4si _2;
  v4si _3;
  v4si _4;
  v4si _5;
  v4si _6;
  v4si _7;
  v4si _8;
  v4si _9;
  v4si _10;
  v4si _11;

  __BB(2):
  _1 = -b_12(D);
  _2 = __VEC_PERM (a_13(D), a_13(D), _Literal (v4si) { 0, 1, 0, 1 });
  _3 = __VEC_PERM (a_13(D), a_13(D), _Literal (v4si) { 1, 0, 1, 0 });
  _4 = _2 + _3;
  _5 = _2 - _3;
  _6 = __VEC_PERM (_4, _5, _Literal (v4si) { 0, 1, 6, 7 });
  _7 = __VEC_PERM (_1, _1, _Literal (v4si) { 0, 1, 0, 1 });
  _8 = __VEC_PERM (_1, _1, _Literal (v4si) { 1, 0, 1, 0 });
  _9 = _7 + _8;
  _10 = _7 - _8;
  _11 = __VEC_PERM (_9, _10, _Literal (v4si) { 0, 1, 6, 7 });
  __MEM <v4si> (p_14(D)) = _6;
  __MEM <v4si> (p_14(D) + 16) = _11;
  return;
}

void __GIMPLE (ssa, startwith ("forwprop")) __attribute__((noipa))
g (v4si *p, v2si a, v4si b)
{
  v4si _1;
  v4si _2;
  v4si _3;
  v4si _4;
  v4si _5;
  v4si _6;
  v4si _7;
  v4si _8;
  v4si _9;
  v4si _10;
  v4si _11;

  __BB(2):
  _1 = -b_12(D);
  _2 = __VEC_PERM (a_13(D), a_13(D), _Literal (v4si) { 0, 1, 0, 1 });
  _3 = __VEC_PERM (a_13(D), a_13(D), _Literal (v4si) { 1, 0, 1, 0 });
  _4 = _2 + _3;
  _5 = _2 - _3;
  _6 = __VEC_PERM (_4, _5, _Literal (v4si) { 0, 1, 6, 7 });
  _7 = __VEC_PERM (_1, _1, _Literal (v4si) { 0, 2, 0, 2 });
  _8 = __VEC_PERM (_1, _1, _Literal (v4si) { 1, 3, 1, 3 });
  _9 = _7 + _8;
  _10 = _7 - _8;
  _11 = __VEC_PERM (_9, _10, _Literal (v4si) { 0, 1, 6, 7 });
  __MEM <v4si> (p_14(D)) = _6;
  __MEM <v4si> (p_14(D) + 16) = _11;
  return;
}

int
main ()
{
  v4si r[2];
  f (r, (v2si) { 1, 3 }, (v2si) { 10, 30 });
  if (r[0][0] != 4 || r[0][1] != 4 || r[0][2] != -2 || r[0][3] != 2
      || r[1][0] != -40 || r[1][1] != -40 || r[1][2] != 20 || r[1][3] != -20)
    __builtin_abort ();
  g (r, (v2si) { 1, 3 }, (v4si) { 10, 20, 30, 40 });
  if (r[0][0] != 4 || r[0][1] != 4 || r[0][2] != -2 || r[0][3] != 2
      || r[1][0] != -30 || r[1][1] != -70 || r[1][2] != 10 || r[1][3] != 10)
    __builtin_abort ();
  return 0;
}
