/* { dg-add-options vect_early_break } */
/* { dg-do compile } */
/* { dg-require-effective-target vect_early_break } */
/* { dg-require-effective-target vect_int } */

#define N 16
#define VAL 7

__attribute__((noipa, noinline))
unsigned long
foo (int *haystack, int needle)
{
  haystack = __builtin_assume_aligned (haystack, 16);
  unsigned int x = 1;

  for (int i = 0; i < N; ++i)
    {
      if (haystack[i] == needle)
	return (unsigned long) x;
      x <<= 1;
    }

  return 0;
}

/* { dg-final { scan-tree-dump "vectorized 1 loops in function" "vect" { target aarch64*-*-* } } } */
/* { dg-final { scan-tree-dump {_[0-9_]+ = \.EXTRACT_FIRST_ACTIVE \(vexit_[0-9_]+, vect_vec_iv_} "vect" { target aarch64*-*-* } } } */
