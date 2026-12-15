/* { dg-do compile { target aarch64_little_endian } } */
/* { dg-options "-O3 -march=armv8-a+sve2p3 -mautovec-preference=asimd-only" } */

#include "vect-early-break-cbranch-sve-live_1.c"

/* Each search can use FIRSTP to get the index of the first matching lane.  */
/* { dg-final { scan-assembler-times {\tfirstp\tx[0-9]+, p[0-9]+, p[0-9]+\.h} 3 } } */
/* { dg-final { scan-assembler-not {\t(?:brkb|cntp|addhn)\t} } } */
