/* { dg-do compile } */
/* { dg-additional-options "-Wno-psabi" } */

typedef int v4si __attribute__((vector_size (16)));

#define S1 0, 2, 0, 2
#define S2 1, 3, 1, 3
#define SO 0, 1, 6, 7

int rt (void) __attribute__((returns_twice));
void g (v4si *);

void
f (v4si *p, v4si a, v4si d)
{
  rt ();
  v4si v1a = __builtin_shufflevector (a, a, S1);
  v4si v2a = __builtin_shufflevector (a, a, S2);
  v4si xa = v1a + v2a, ya = v1a - v2a;
  a = a + d;
  v4si v1b = __builtin_shufflevector (a, a, S1);
  v4si v2b = __builtin_shufflevector (a, a, S2);
  v4si outb = __builtin_shufflevector (v1b + v2b, v1b - v2b, SO);
  v4si outa = __builtin_shufflevector (xa, ya, SO);
  p[0] = outa;
  p[1] = outb;
  g (p);
  p[2] = a;
}
