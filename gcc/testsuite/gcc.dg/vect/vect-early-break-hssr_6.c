/* { dg-add-options vect_hssr } */
/* { dg-do compile } */
/* { dg-additional-options "-fdump-tree-vect-details" } */
/* { dg-require-effective-target vect_hssr } */

/* Check we use HSSR when there are multiple lanes, just not in the loads. */

#include <stdint.h>

void
f (unsigned int *__restrict out, const unsigned short *__restrict in, int n)
{
  for (long int i = 0; i < n; i++)
    {
      if (in[i] > 100)
	return;

      out[i * 2] = in[i] + 1;
      out[i * 2 + 1] = in[i] + 2;
    }
}

/* { dg-final { scan-tree-dump {Analysis succeeded with vector mode [^\n]+ and HSSR} "vect" } } */
/* { dg-final { scan-tree-dump {add new stmt[^\n]*MASK_FF_HSSR_LOAD} "vect" } } */
