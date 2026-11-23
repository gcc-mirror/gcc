/* PR tree-optimization/125672 */
/* A diamond whose PHI argument is computed after the earlier condition is
   not merged.  */
/* { dg-do compile } */
/* { dg-options "-O2 -fdump-tree-mergediam-details -fdump-tree-mergephi2" } */

float
f (float c, float d, float a, float b, float p, float *o)
{
  float x = c > d ? a : b;
  o[0] = x * a;
  o[1] = x * b;
  float s = x * p;
  o[2] = s;
  o[3] = s * s;
  float y = c > d ? s : p;
  return x + y;
}

/* { dg-final { scan-tree-dump-times "if \\(c_\[0-9\]+\\(D\\) > d_" 2 "mergephi2" } } */
/* { dg-final { scan-tree-dump-not "Merging diamond" "mergediam" } } */
