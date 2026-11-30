/* { dg-do compile } */
/* { dg-options "-O2 -mlittle-endian" } */

#include "named-operand-lanes.h"

/* { dg-final { scan-assembler-times {\tdup\tv0\.4s, v0\.s\[1\]\n} 1 } } */
/* { dg-final { scan-assembler-times {\tins\tv0\.s\[1\], v1\.s\[0\]\n} 1 } } */
/* { dg-final { scan-assembler-times {\tins\tv0\.s\[1\], v1\.s\[2\]\n} 1 } } */
/* { dg-final { scan-assembler-times {\tumov\tw0, v0\.s\[2\]\n} 1 } } */
/* { dg-final { scan-assembler-times {\tfmul\tv0\.4s, v0\.4s, v[0-9]+\.s\[1\]\n} 1 } } */
/* { dg-final { scan-assembler-times {\tins\tv0\.s\[1\], w0\n} 1 } } */
/* { dg-final { scan-assembler-times {\tld1\t\{v0\.s\}\[2\], \[x0\]\n} 1 } } */
/* { dg-final { scan-assembler-times {\tfmls\tv[0-9]+\.4s, v[0-9]+\.4s, v[0-9]+\.s\[1\]\n} 1 } } */
/* { dg-final { scan-assembler-times {\tfmls\ts[0-9]+, s[0-9]+, v[0-9]+\.s\[2\]\n} 1 } } */
