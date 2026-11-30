/* { dg-options "-O2" } */

#include <arm_sve.h>

svint64_t f1 (svint64_t x) { return svdup_lane (x, 7); }
svint64_t f2 (svint64_t x) { return svdup_lane (x, 8); }
svint64_t f3 (svint64_t x) { return svdup_lane (x, 0x2000000000000001ULL); }
svuint64_t f4 (svuint64_t x) { return svdup_lane (x, 0x2000000000000000ULL); }
svfloat64_t f5 (svfloat64_t x) { return svdup_lane (x, 0xe000000000000003ULL); }
svint64_t f6 (svint64_t x) { return svdupq_lane (x, 0x8000000000000001ULL); }

/* { dg-final { scan-assembler-times {\tdup\tz[0-9]+\.d, z[0-9]+\.d\[7\]\n} 1 } } */
/* { dg-final { scan-assembler-times {\ttbl\tz[0-9]+\.d, {z[0-9]+\.d}, z[0-9]+\.d\n} 5 } } */
