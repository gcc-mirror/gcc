/* { dg-do compile { target aarch64_asm_sve_ok } } */
/* { dg-options "-O3 -fno-trapping-math -march=armv8-a+sve -mautovec-preference=sve-only --param vect-epilogues-nomask=0 -fdump-tree-optimized" } */

float
last_s32_to_f32 (int *restrict a, int *restrict b,
		 int *restrict c, int n)
{
  float last = 0.0f;
  for (int i = 0; i < n; ++i)
    {
      int x = a[i] + b[i];
      c[i] = x;
      last = (float) x;
    }
  return last;
}

int
last_f32_to_s32 (float *restrict a, float *restrict b,
		 float *restrict c, int n)
{
  int last = 0;
  for (int i = 0; i < n; ++i)
    {
      float x = a[i] + b[i];
      c[i] = x;
      last = (int) x;
    }
  return last;
}

/* { dg-final { scan-tree-dump-times {_[0-9]+ = \.EXTRACT_LAST_ACTIVE \(loop_mask_[0-9]+, vect_x_[0-9]+\.[0-9]+_[0-9]+\);\n  last_[0-9]+ = \(float\) _[0-9]+;} 1 "optimized" } } */
/* { dg-final { scan-tree-dump-times {_[0-9]+ = \.EXTRACT_LAST_ACTIVE \(loop_mask_[0-9]+, vect_x_[0-9]+\.[0-9]+_[0-9]+\);\n  last_[0-9]+ = \(int\) _[0-9]+;} 1 "optimized" } } */
