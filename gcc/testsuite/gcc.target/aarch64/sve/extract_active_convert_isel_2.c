/* { dg-do compile } */
/* { dg-options "-O2 -fgimple -ftrapping-math -march=armv8-a+sve" } */

#include "extract_active_convert_isel_1.c"

/* Converting discarded lanes can raise exceptions.  */
/* { dg-final { scan-assembler-times {\tscvtf\tz[0-9]+\.s,} 2 } } */
/* { dg-final { scan-assembler-times {\tfcvtzs\tz[0-9]+\.s,} 2 } } */
