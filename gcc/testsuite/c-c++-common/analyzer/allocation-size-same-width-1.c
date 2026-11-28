#include <stdlib.h>
#include <stdint.h>
#include <stdio.h>

struct s { long n; int m; };

/* Verify we don't ICE when the representative tree for a same-width
   view of an untouched field has a different signedness.  */

void test_1 (struct s s)
{
  if (s.n == 5)
    {
      int *q = (int *) malloc (s.n); /* { dg-warning "allocated buffer size is not a multiple of the pointee's size" } */
      /* { dg-message "allocated 's\\.(s::)?n' bytes here" "note" { target *-*-* } .-1 } */
      free (q);
    }
}

/* Verify that a constant on one view of the bits is found even when the
   view used for the allocation size has a non-constant constraint.  */

void test_2 (void)
{
  int32_t n;
  scanf ("%i", &n);
  void *ptr = malloc (n);
  if ((size_t) n > 2 && n == 5)
    {
      int32_t *iptr = (int32_t *) ptr; /* { dg-warning "allocated buffer size is not a multiple of the pointee's size" } */
      free (iptr);
    }
  else
    free (ptr);
}
