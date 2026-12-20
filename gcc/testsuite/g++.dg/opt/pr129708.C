/* { dg-do run { target c++11 } } */
/* { dg-options "-O2 -Wno-psabi" } */
/* PR tree-optimization/129708 */

typedef __attribute__((vector_size (4 * sizeof (int)))) int vec4;

struct s
{
  char a[sizeof (vec4)];
};

__attribute__((noipa)) vec4
f (short *a, s &b, int l)
{
  vec4 total = vec4 {0};
  for (int i = 0; i < l; i++)
    if (a[i])
      total += *(vec4 *) (b.a);
  return total;
}

static char store[4096] __attribute__((aligned (64)));
__attribute__((noinline)) static char *raw (void) { return store; }

int
main ()
{
  /* B is only aligned for S, so the vector load must stay conditional.  */
  s &b = *(s *) (raw () + alignof (s));
  short a[4] = {};
  f (a, b, 4);
  return 0;
}
