/* PR tree-optimization/128599 */
/* { dg-do run } */
/* { dg-add-options vect_early_break } */
/* { dg-require-effective-target vect_early_break_hw } */
/* { dg-require-effective-target vect_int } */
/* { dg-require-effective-target mmap } */
/* { dg-require-effective-target sysconf } */
/* { dg-additional-options "-O3 --param vect-max-peeling-for-alignment=0" } */

#include "vect-early-break-pr128599-2.c"
