/* PR target/130180 */
/* { dg-do compile } */
/* { dg-options "-O2 -mavx512f" } */

typedef double V __attribute__((vector_size (128)));
typedef double H __attribute__((vector_size (64)));
typedef int W __attribute__((vector_size (64)));

void
f (W *a, H *r)
{
  V t = __builtin_convertvector (*a, V);
  *r = __builtin_shufflevector (t, t, 8, 9, 10, 11, 12, 13, 14, 15);
}
