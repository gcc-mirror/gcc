/* { dg-do compile } */
/* { dg-options "-O3 -msve-vector-bits=256" } */

/* Check that the constant predicates are not built with a TRN1 of
   doubleword elements and that f_253 loads its predicate from memory.  */
#include "pr128913.c"

/* { dg-final { scan-assembler-not {\ttrn1\tp[0-9]+\.d,} } } */
/* { dg-final { scan-assembler {\tldr\tp[0-9]+, \[} } } */
