/* { dg-do compile } */

/* { dg-options "-O2 --param=vect-hssr-usage=3 -fno-vect-cost-model -fno-schedule-insns -fdump-tree-vect-details" } */

/* Check if there is risk of overflow! Then we should have the VF read in the
   loop body to increment by exactly the number of processed elements.  */

/* { dg-final { check-function-bodies "**" "" } } */

#include <stdint.h>

/*
** foo:
** ...
** 	cntp\tx[0-9]+, p[0-9]+, p[0-9]+\.b
** ...
** 	whilelo	p[0-9]+.b, x[0-9]+, x[0-9]+
** 	b.any	.L[0-9]+
** ...
*/
int foo (char *restrict a, char *restrict b, uint64_t N) {
  for (uint64_t i = 0; i < N; i++)
   {
     if (a[i] == b[i])
       return 1;
   }
   return 0;
}

/* { dg-final { scan-tree-dump {Analysis succeeded with vector mode [^\n]+ and HSSR} "vect" } } */
/* { dg-final { scan-tree-dump {add new stmt[^\n]*MASK_FF_HSSR_LOAD} "vect" } } */
