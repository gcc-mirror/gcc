/* { dg-add-options vect_hssr } */
/* { dg-do compile } */
/* { dg-additional-options "-fdump-tree-vect-details --param=vect-hssr-usage=3" } */
/* { dg-require-effective-target vect_hssr } */

/* Check we use HSSR when there is a load just used for side effects, and that
   it gets scheduled correctly and does not ICE. */

#include <stdint.h>

int
foo (unsigned char *restrict a, unsigned char *restrict b,
     unsigned char *restrict c, unsigned char *restrict out, uint64_t N)
{
  for (uint32_t i = 0; i < N; i++)
    {
      if (a[i] == 0)
	break;
      out[i] = b[i];
      if (c[i] == 0)
	break;
    }
  return 0;
}

/* { dg-final { scan-tree-dump {Analysis succeeded with vector mode [^\n]+ and HSSR} "vect" } } */
/* { dg-final { scan-tree-dump {add new stmt[^\n]*MASK_FF_HSSR_LOAD} "vect" } } */

