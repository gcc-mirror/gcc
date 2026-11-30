/* { dg-do compile } */
/* { dg-options "-O2 -mlittle-endian" } */

#include "named-operand-lanes.h"

/* { dg-final { scan-assembler-times {\tdup\tv0\.4s, v0\.s\[1\]\n} 1 } } */
/* { dg-final { scan-assembler-times {\tumov\tw0, v0\.s\[2\]\n} 1 } } */
/* { dg-final { scan-assembler-times {\tfmul\tv0\.4s, v0\.4s, v[0-9]+\.s\[1\]\n} 1 } } */
