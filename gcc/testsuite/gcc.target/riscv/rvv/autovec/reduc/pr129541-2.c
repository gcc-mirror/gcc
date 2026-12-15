/* { dg-do compile } */
/* { dg-additional-options "-march=rv64gcv_zvl256b -mabi=lp64d -fdump-tree-vect-details" } */

/* PR tree-optimization/129541: Verify that removing the bogus epilogue cost
   for FOLD_LEFT_REDUCTION allows a profitable 8-element in-order FP sum to
   vectorize on RVV (zvl256b).  */

float
sum_8 (const float *a)
{
  float sum = 0.0f;
  for (int i = 0; i < 8; ++i)
    sum += a[i];
  return sum;
}

/* { dg-final { scan-tree-dump "LOOP VECTORIZED" "vect" } } */
/* { dg-final { scan-tree-dump-not "times vector_stmt costs \[0-9\]+ in epilogue" "vect" } } */
/* { dg-final { scan-tree-dump-not "times vec_to_scalar costs \[0-9\]+ in epilogue" "vect" } } */
/* { dg-final { scan-assembler-times {\tvfredosum\.vs\t} 1 } } */
