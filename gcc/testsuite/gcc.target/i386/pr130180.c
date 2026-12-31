/* PR target/130180 */
/* { dg-do compile } */
/* { dg-options "-O0 -mavx512f -Wno-psabi" } */

typedef double V __attribute__((vector_size (128)));
typedef int W __attribute__((vector_size (64)));

V
f (W a)
{
  return __builtin_convertvector (a, V);
}
