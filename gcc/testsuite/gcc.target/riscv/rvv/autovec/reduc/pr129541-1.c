/* { dg-do compile } */
/* { dg-additional-options "-march=rv64gcv_zvl256b -mabi=lp64d -fdump-tree-vect-details" } */

/* PR tree-optimization/129541: Verify that FOLD_LEFT_REDUCTION with native
   IFN_FOLD_LEFT_PLUS does not charge any reduction epilogue cost.  */

float
sum_f32 (const float *a, int n)
{
  float sum = 0.0f;
  for (int i = 0; i < n; ++i)
    sum += a[i];
  return sum;
}

/* { dg-final { scan-tree-dump "vect_model_reduction_cost: inside_cost = \[0-9\]+, prologue_cost = 0, epilogue_cost = 0" "vect" } } */
/* { dg-final { scan-tree-dump-not "times vector_stmt costs \[0-9\]+ in epilogue" "vect" } } */
/* { dg-final { scan-tree-dump-not "times vec_to_scalar costs \[0-9\]+ in epilogue" "vect" } } */
/* { dg-final { scan-assembler-times {\tvfredosum\.vs\t} 1 } } */
