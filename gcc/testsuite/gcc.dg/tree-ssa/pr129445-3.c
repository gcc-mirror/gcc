/* PR tree-optimization/129445 */
/* { dg-do compile } */
/* { dg-options "-O2 -fipa-pta -fdump-tree-optimized" } */

#include "pr129445-1.c"

/* { dg-final { scan-tree-dump-not "return 1;" "optimized" } } */
