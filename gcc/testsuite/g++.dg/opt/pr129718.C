/* { dg-do run { target c++11 } } */
/* { dg-options "-O2 -Wno-psabi" } */
/* PR tree-optimization/129718 */

#include <new>

typedef __attribute__((vector_size (4 * sizeof (int)))) int vec4;

struct s
{
  char a[sizeof (vec4)];
  vec4 f (short *a, int l);
};

__attribute__((noipa)) vec4
s::f (short *a, int l)
{
  vec4 total = vec4 {0};
  for (int i = 0; i < l; i++)
    if (a[i])
      total += *(vec4 *) (this->a);
  return total;
}

static char store[4096] __attribute__((aligned (64)));
__attribute__((noinline)) static char *raw (void) { return store; }

int
main ()
{
  /* The object is only aligned for S, so the vector load must stay
     conditional.  */
  s &b = *new (raw () + alignof (s)) s{};
  short a[4] = {};
  b.f (a, 4);
  return 0;
}
