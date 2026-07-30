/* { dg-do compile } */
/* { dg-options "-O2 -ftree-vectorize -fdump-tree-slp2-details -fvect-cost-model=unlimited" } */

__attribute__ ((noipa)) void
narrow_call (int *out, const long long *in)
{
  out[0] = __builtin_popcountll (in[0]);
  out[1] = __builtin_popcountll (in[1]);
}

/* { dg-final { scan-tree-dump "not vectorized: relevant stmt not supported: .* __builtin_popcountll" "slp2" } } */
