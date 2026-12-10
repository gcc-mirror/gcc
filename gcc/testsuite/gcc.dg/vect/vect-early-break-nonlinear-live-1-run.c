/* { dg-add-options vect_early_break } */
/* { dg-do run } */
/* { dg-require-effective-target vect_early_break_hw } */
/* { dg-require-effective-target vect_int } */

#include <assert.h>
#include "tree-vect.h"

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

#define CHECK_MATCH(POS)			  \
  void						  \
  check_match_ ## POS (void)			  \
  {						  \
    int input[N] __attribute__((aligned (16))) = { \
      [0 ... N-1] = 0				  \
    };						  \
    input[POS] = VAL;				  \
    unsigned long res = foo (input, VAL);	  \
    assert (res == (1UL << POS));		  \
  }

CHECK_MATCH (0)
CHECK_MATCH (3)
CHECK_MATCH (15)

#undef CHECK_MATCH
#define CHECK_MATCH(POS) check_match_ ## POS ()

int
main (void)
{
  check_vect ();

  CHECK_MATCH (0);
  CHECK_MATCH (3);
  CHECK_MATCH (15);
  return 0;
}

/* { dg-final { scan-tree-dump "vectorized 1 loops in function" "vect" { target { aarch64*-*-* } } } } */
