/* Check we can derive scalar IV return value from the vectorized loop.  */
/* { dg-add-options vect_early_break } */
/* { dg-do compile } */
/* { dg-require-effective-target vect_early_break } */
/* { dg-require-effective-target vect_int } */

int
foo (int *haystack, int needle)
{
  int i = 0;
  while (1)
    {
      if (haystack[i] == needle)
	return i;
      i++;
     }
}

/* { dg-final { scan-tree-dump "Loop being analyzed as uncounted." "vect" } } */
/* { dg-final { scan-tree-dump "vectorized 1 loops in function" "vect" } } */
/* AArch64 extracts the IV value directly from the first active vector lane.  */
/* { dg-final { scan-tree-dump {_[0-9_]+ = \.EXTRACT_FIRST_ACTIVE \(vexit_[0-9_]+, vect_i_[0-9_.]+\)} "vect" { target aarch64*-*-* } } } */
/* { dg-final { scan-tree-dump {_[0-9_]+ = \.VEC_EXTRACT \(vect_i_[0-9_.]+, vexit_[0-9_]+\)} "vect" { target riscv*-*-* } } } */
/* Other targets still reset the scalar IV to repeat the last vector
   iteration in the scalar epilogue loop.  */
/* { dg-final { scan-tree-dump {_[0-9_]+ = BIT_FIELD_REF <vect_i_[0-9_.]+, [0-9]+, 0>} "vect" { target { ! { aarch64*-*-* riscv*-*-* } } } } } */
