/* { dg-do compile } */
/* { dg-options "-O2 -fdump-tree-forwprop1-details -Wno-psabi" } */
/* { dg-additional-options "-msse2" { target i?86-*-* x86_64-*-* } } */

/* These two sequences can only be blended in the swapped order.  */

typedef int v4si __attribute__((vector_size (16)));

#define S1 (v4si) { 0, 2, 0, 2 }
#define S2 (v4si) { 1, 3, 1, 3 }
#define SO (v4si) { 0, 1, 6, 7 }

void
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

/* { dg-final { scan-tree-dump "Vec perm simplify sequences have been blended" "forwprop1" { target { aarch64*-*-* i?86-*-* x86_64-*-* } } } } */
