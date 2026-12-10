/* { dg-add-options vect_early_break } */
/* { dg-do compile } */
/* { dg-require-effective-target vect_early_break } */
/* { dg-require-effective-target vect_int } */

#define VAL 7

__attribute__((noipa, noinline))
unsigned long
foo (int *haystack, int needle)
{
  haystack = __builtin_assume_aligned (haystack, 16);
  unsigned int x = 1;

  while (1)
    {
      if (*haystack == needle)
	return (unsigned long) x;
      x <<= 1;
      haystack++;
    }
}

/* { dg-final { scan-tree-dump "Loop being analyzed as uncounted." "vect" } } */
/* { dg-final { scan-tree-dump "Peeling for epilogue is not supported for this nonlinear induction" "vect" } } */
