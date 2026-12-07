/* { dg-do run } */
/* { dg-additional-options "-Wno-psabi" } */

typedef int v4si __attribute__((vector_size (16)));
typedef int v8si __attribute__((vector_size (32)));

#define S1 0, 2, 0, 2
#define S2 1, 3, 1, 3
#define SO 0, 1, 6, 7

__attribute__((noipa)) void
f (v4si *p, v8si *q, v4si a)
{
  v4si v1a = __builtin_shufflevector (a, a, S1);
  v4si v2a = __builtin_shufflevector (a, a, S2);
  v4si outa = __builtin_shufflevector (v1a + v2a, v1a - v2a, SO);
  v8si w = *q;
  v4si in2 = __builtin_shufflevector (w, w, 4, 5, 6, 7);
  v4si v1b = __builtin_shufflevector (in2, in2, S1);
  v4si v2b = __builtin_shufflevector (in2, in2, S2);
  v4si outb = __builtin_shufflevector (v1b + v2b, v1b - v2b, SO);
  p[0] = outa;
  p[1] = outb;
}

int
main (void)
{
  v4si r[2], a = { 1, 2, 3, 4 };
  v8si w = { 0, 0, 0, 0, 10, 20, 30, 40 };
  f (r, &w, a);
  if (r[0][0] != 3 || r[0][1] != 7 || r[0][2] != -1 || r[0][3] != -1
      || r[1][0] != 30 || r[1][1] != 70 || r[1][2] != -10 || r[1][3] != -10)
    __builtin_abort ();
  return 0;
}
