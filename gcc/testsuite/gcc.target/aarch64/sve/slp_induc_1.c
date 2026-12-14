/* { dg-do compile } */
/* { dg-options "-O2 -ftree-vectorize -msve-vector-bits=256 -fdump-tree-vect-details" } */

/* A two-lane SLP induction with fixed-length SVE vectors, whose initial
   values and steps are loop-invariant but not constant.  The group size
   divides the number of elements, so it takes the same periodic path as
   variable-length vectors.  */

void __attribute__ ((noipa))
f (int *__restrict a, int n, int b0, int b1, int s0, int s1)
{
  int l0 = b0, l1 = b1;
  for (int i = 0; i < n; ++i)
    {
      a[i * 2 + 0] = l0;
      a[i * 2 + 1] = l1;
      l0 += s0;
      l1 += s1;
    }
}

/* { dg-final { scan-tree-dump-times "transform induction phi" 1 "vect" } } */
