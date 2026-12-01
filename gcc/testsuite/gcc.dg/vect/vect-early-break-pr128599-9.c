/* PR tree-optimization/128599 */
/* { dg-do run } */
/* { dg-add-options vect_early_break } */
/* { dg-require-effective-target vect_early_break_hw } */
/* { dg-require-effective-target vect_int } */
/* { dg-require-effective-target mmap } */
/* { dg-require-effective-target sysconf } */
/* { dg-additional-options "-O3" } */

/* The two inputs cannot both be aligned by the same amount of peeling.  */
#define INPUT_OFFSET 1
#include "vect-early-break-pr128599-8.c"
