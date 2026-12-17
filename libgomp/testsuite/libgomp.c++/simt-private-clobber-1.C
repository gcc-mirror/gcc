// A variable in a 'private' clause of an offloaded SIMD loop that, after
// inlining, gets partially clobbered through a MEM_REF of its address: here,
// 'MEM <struct inner> [(struct inner *)&x + 8B] ={v} {CLOBBER(bob)}', from the
// constructor of 'x.in'.  For nvptx offloading, the 'ompdevlow' pass removes
// such a clobber of the variable that it privatizes for each SIMT lane.
// ('struct inner' has no destructor: a type with a non-trivial destructor
// isn't supported yet for SIMT privatization.)

#include <new>

struct inner
{
  long a[2];
  inner () {}
  inner (long v) : a{v, 0} {}
};

struct s
{
  long b;
  inner in;
  int n;
};

#pragma omp begin declare target
__attribute__((noipa)) static long
sum (const s *p)
{
  return p->b + p->in.a[0] + p->in.a[1] + p->n;
}
#pragma omp end declare target

int
main ()
{
  long r[64];
  s x;
  #pragma omp target simd map(from: r) private(x)
  for (int i = 0; i < 64; i++)
    {
      x.b = i;
      new (&x.in) inner (i + 1);
      x.n = 4;
      r[i] = sum (&x);
    }
  for (int i = 0; i < 64; i++)
    if (r[i] != 2 * i + 5)
      __builtin_abort ();
  return 0;
}
