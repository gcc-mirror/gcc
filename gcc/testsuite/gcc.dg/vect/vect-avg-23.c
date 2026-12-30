/* PR tree-optimization/128404 */
/* { dg-do compile } */
/* { dg-require-effective-target vect_int } */

#define SIGNEDNESS unsigned

#include "vect-avg-22.c"

/* { dg-final { scan-tree-dump "vect_recog_average_pattern: detected" "vect" } } */
