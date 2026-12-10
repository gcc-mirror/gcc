/* { dg-do compile { target aarch64_asm_sve_ok } } */
/* { dg-options "-O3 -fno-trapping-math -fno-vect-cost-model -march=armv8-a+sve -mautovec-preference=sve-only -fdump-tree-isel" } */

#include "cond_vec_cmp_float_1.c"

/* With trapping math disabled the second comparison can use the first
   comparison's result as its governing predicate.  */
/* { dg-final { scan-tree-dump-times "\\.COND_VEC_CMP" 1 "isel" } } */
