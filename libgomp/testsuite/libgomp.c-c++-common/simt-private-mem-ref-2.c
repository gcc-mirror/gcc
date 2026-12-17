/* Like 'simt-private-mem-ref-1.c', but with an aggregate local to the body of
   the offloaded SIMD loop instead of a variable in a 'private' clause.  */

/* Privatize for each SIMT lane; SIMT loop cloning remap the 'private' clause.
   { dg-xfail-run-if TODO { offload_device_nvptx } } */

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
  #pragma omp target simd map(from: b)
  for (int i = 0; i < 64; i++)
    {
      struct s x;
      init (&x, i);
      b[i] = sum (&x) + x.a[3];
    }
  for (int i = 0; i < 64; i++)
    if (b[i] != 4 * i + 7)
      __builtin_abort ();
  return 0;
}
