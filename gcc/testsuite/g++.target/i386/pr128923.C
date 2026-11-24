/* PR target/128923 */
/* { dg-do compile { target { ! ia32 } } } */
/* { dg-options "-O2 -Wno-psabi" } */

typedef float v2sf __attribute__((vector_size (8)));

v2sf max1 (v2sf a, v2sf b) { return a > b ? a : b; }
v2sf max2 (v2sf a, v2sf b) { return a < b ? b : a; }
v2sf min1 (v2sf a, v2sf b) { return a < b ? a : b; }
v2sf min2 (v2sf a, v2sf b) { return a > b ? b : a; }
v2sf relu (v2sf a) { v2sf z = {}; return a > z ? a : z; }
v2sf relu2 (v2sf a) { v2sf z = {}; return a > z ? z : a; }

v2sf
clamp (v2sf x, v2sf lo, v2sf hi)
{
  v2sf t = x > lo ? x : lo;
  return hi < t ? hi : t;
}

/* { dg-final { scan-assembler-times "maxps" 4 } } */
/* { dg-final { scan-assembler-times "minps" 4 } } */
/* { dg-final { scan-assembler-not "cmp\[a-z\]*ps" } } */
/* { dg-final { scan-assembler-not "blendvps" } } */
