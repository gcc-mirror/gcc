// Check that offloaded simd loops copy out lastprivate references under
// SIMT: the value of the last lane must reach the referenced variable.
// This used to ICE in lower_lastprivate_clauses.  N is not a multiple of
// the warp size.

// { dg-do run }
// { dg-additional-options "-O2" }
// { dg-xfail-if "--param=offload-gpu-mode=simt-directed needs the amdgcn SIMT series" { offload_target_amdgcn } }
// { dg-additional-options "--param=offload-gpu-mode=simt-directed" { target offload_target_amdgcn } }

#include <cstdlib>

const int n = 100;

#pragma omp begin declare target
void
lastpriv (int *b, int &x)
{
  #pragma omp simd lastprivate(x)
  for (int i = 0; i < n; i++)
    {
      x = 3 * i + 1;
      b[i] = x;
    }
}
#pragma omp end declare target

int
main ()
{
  int b[n], x;

  for (int i = 0; i < n; i++)
    b[i] = -1;
  x = 0;
  #pragma omp target map(tofrom: b, x)
  lastpriv (b, x);
  for (int i = 0; i < n; i++)
    if (b[i] != 3 * i + 1)
      abort ();
  if (x != 3 * (n - 1) + 1)
    abort ();

  return 0;
}
