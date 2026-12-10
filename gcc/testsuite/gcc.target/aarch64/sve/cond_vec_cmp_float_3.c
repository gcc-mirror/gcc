/* { dg-do compile } */
/* { dg-options "-O3 -fno-vect-cost-model -march=armv8-a+sve -mautovec-preference=sve-only -fdump-tree-isel" } */

/* Per-function options can enable signaling NaNs without trapping math.
   Keep both comparisons: predication could suppress an sNaN exception.  */
__attribute__ ((optimize ("no-trapping-math", "signaling-nans")))
void
f (const float *restrict a, const float *restrict b,
   const float *restrict c, const float *restrict d, int *restrict out)
{
  for (int i = 0; i < 64; ++i)
    out[i] = (a[i] == b[i]) & (c[i] == d[i]);
}

/* { dg-final { scan-tree-dump-not "\\.COND_VEC_CMP" "isel" } } */
