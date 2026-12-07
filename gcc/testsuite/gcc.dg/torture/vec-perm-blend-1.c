/* Blending two vec perm simplify sequences must not move a use of the
   second sequence's input above its definition.  */
/* { dg-do run } */
/* { dg-additional-options "-Wno-psabi" } */

typedef int v4si __attribute__((vector_size (16)));

#define S1 (v4si) { 0, 2, 0, 2 }
#define S2 (v4si) { 1, 3, 1, 3 }
#define SO (v4si) { 0, 1, 6, 7 }

__attribute__((noipa)) void
f (v4si *p, v4si a, v4si b)
{
  v4si v2a = __builtin_shuffle (a, a, S2);
  v4si in2 = b + a;
  v4si v1a = __builtin_shuffle (a, a, S1);
  v4si outa = __builtin_shuffle (v1a + v2a, v1a - v2a, SO);
  v4si v1b = __builtin_shuffle (in2, in2, S1);
  v4si v2b = __builtin_shuffle (in2, in2, S2);
  v4si outb = __builtin_shuffle (v1b + v2b, v1b - v2b, SO);
  p[0] = outa;
  p[1] = outb;
}

/* Only the swapped order can blend here.  */

__attribute__((noipa)) void
g (v4si *p, v4si a, v4si b)
{
  v4si v1a = __builtin_shuffle (a, a, S1);
  v4si v2a = __builtin_shuffle (a, a, S2);
  v4si in2 = b + a;
  v4si v1b = __builtin_shuffle (in2, in2, S1);
  v4si v2b = __builtin_shuffle (in2, in2, S2);
  v4si xb = v1b + v2b;
  v4si yb = v1b - v2b;
  v4si outa = __builtin_shuffle (v1a + v2a, v1a - v2a, SO);
  v4si outb = __builtin_shuffle (xb, yb, SO);
  p[0] = outa;
  p[1] = outb;
}

int
main (void)
{
  v4si r[2], a = { 1, 2, 3, 4 }, b = { 10, 20, 30, 40 };
  f (r, a, b);
  if (r[0][0] != 3 || r[0][1] != 7 || r[0][2] != -1 || r[0][3] != -1
      || r[1][0] != 33 || r[1][1] != 77 || r[1][2] != -11 || r[1][3] != -11)
    __builtin_abort ();
  g (r, a, b);
  if (r[0][0] != 3 || r[0][1] != 7 || r[0][2] != -1 || r[0][3] != -1
      || r[1][0] != 33 || r[1][1] != 77 || r[1][2] != -11 || r[1][3] != -11)
    __builtin_abort ();
  return 0;
}
