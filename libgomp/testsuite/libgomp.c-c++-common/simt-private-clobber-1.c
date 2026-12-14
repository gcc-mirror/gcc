/* A function inlined into the body of an offloaded SIMD loop, with an
   addressable local variable whose clobber is the last statement of its
   basic block.  For nvptx offloading, the 'ompdevlow' pass, when it removed
   that clobber of the variable that it had privatized for each SIMT lane,
   stepped back from the end of the block, which crashed the compiler.  */

/* { dg-do run } */
/* { dg-additional-options "-O2" } */

#pragma omp begin declare target
__attribute__((noipa)) static void
get (const int *x, int *y)
{
  *y = *x + 1;
}

static inline void
f (int i, int *y)
{
  if (i % 3)
    {
      int t = i;
      get (&t, y);
    }
}
#pragma omp end declare target

int
main (void)
{
  int b[64];
  #pragma omp target simd map(from: b)
  for (int i = 0; i < 64; i++)
    {
      b[i] = 0;
      f (i, &b[i]);
    }
  for (int i = 0; i < 64; i++)
    if (b[i] != (i % 3 ? i + 1 : 0))
      __builtin_abort ();
  return 0;
}
