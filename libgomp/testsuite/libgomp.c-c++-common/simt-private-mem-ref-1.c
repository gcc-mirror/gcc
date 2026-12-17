/* A variable in a 'private' clause of an offloaded SIMD loop that, after
   inlining, is accessed through a MEM_REF of its address.  For nvptx
   offloading, the 'ompdevlow' pass left such accesses to the variable that
   it had privatized for each SIMT lane: an ICE in 'make_decl_rtl', or here,
   the access got lost.  */

struct s
{
  long a[4];
  int n;
};

#pragma omp begin declare target
static inline void
init (struct s *p, int i)
{
  p->a[0] = i;
  /* After inlining, 'MEM <long unsigned int> [(long unsigned int *)&x + 8B]'.  */
  *(unsigned long *) &p->a[1] = i + 1;
  p->a[2] = 0;
  p->a[3] = i + 3;
  p->n = 4;
}

__attribute__((noipa)) static long
sum (const struct s *p)
{
  long r = 0;
  for (int k = 0; k < p->n; k++)
    r += p->a[k];
  return r;
}
#pragma omp end declare target

int
main (void)
{
  long b[64];
  struct s x;
  #pragma omp target simd map(from: b) private(x)
  for (int i = 0; i < 64; i++)
    {
      init (&x, i);
      b[i] = sum (&x) + x.a[3];
    }
  for (int i = 0; i < 64; i++)
    if (b[i] != 4 * i + 7)
      __builtin_abort ();
  return 0;
}
